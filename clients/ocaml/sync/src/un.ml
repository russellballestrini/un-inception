#!/usr/bin/env ocaml
(* PUBLIC DOMAIN - NO LICENSE, NO WARRANTY
 *
 * This is free public domain software for the public good of a permacomputer hosted
 * at permacomputer.com - an always-on computer by the people, for the people. One
 * which is durable, easy to repair, and distributed like tap water for machine
 * learning intelligence.
 *
 * The permacomputer is community-owned infrastructure optimized around four values:
 *
 *   TRUTH    - First principles, math & science, open source code freely distributed
 *   FREEDOM  - Voluntary partnerships, freedom from tyranny & corporate control
 *   HARMONY  - Minimal waste, self-renewing systems with diverse thriving connections
 *   LOVE     - Be yourself without hurting others, cooperation through natural law
 *
 * This software contributes to that vision by enabling code execution across 42+
 * programming languages through a unified interface, accessible to all. Code is
 * seeds to sprout on any abandoned technology.
 *
 * Learn more: https://www.permacomputer.com
 *
 * Anyone is free to copy, modify, publish, use, compile, sell, or distribute this
 * software, either in source code form or as a compiled binary, for any purpose,
 * commercial or non-commercial, and by any means.
 *
 * NO WARRANTY. THE SOFTWARE IS PROVIDED "AS IS" WITHOUT WARRANTY OF ANY KIND.
 *
 * That said, our permacomputer's digital membrane stratum continuously runs unit,
 * integration, and functional tests on all of it's own software - with our
 * permacomputer monitoring itself, repairing itself, with minimal human in the
 * loop guidance. Our agents do their best.
 *
 * Copyright 2025 TimeHexOn & foxhop & russell@unturf
 * https://www.timehexon.com
 * https://www.foxhop.net
 * https://www.unturf.com/software
 *)

(** {1 unsandbox OCaml SDK}

    Secure code execution in sandboxed containers.

    {2 Library Usage}
    {[
      (* Simple execution *)
      let result = Un.execute "python" "print('Hello World')" () in
      print_endline result.stdout

      (* Using Client for stored credentials *)
      let client = Un.Client.create ~public_key:"unsb-pk-..." ~secret_key:"unsb-sk-..." () in
      let result = Un.Client.execute client "python" code in
      print_endline result.stdout

      (* Async execution *)
      let job = Un.execute_async "python" long_code () in
      let result = Un.wait job.job_id () in
      print_endline result.stdout
    ]}

    {2 CLI Usage}
    {[
      chmod +x un.ml
      ./un.ml script.py
      ./un.ml session --shell python3
      ./un.ml service --name web --ports 80
    ]}

    {2 Authentication}
    Credentials are loaded in priority order:
    + Function arguments (public_key, secret_key)
    + Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
    + Config file (~/.unsandbox/accounts.csv)
*)

#load "unix.cma";;
#load "str.cma";;

(* ============================================================================
   Configuration
   ============================================================================ *)

(** API base URL *)
let api_base =
  let url = try Sys.getenv "UNSANDBOX_API_URL" with Not_found -> "" in
  let url = if url = "" then "https://api.unsandbox.com" else url in
  let rec strip u =
    let n = String.length u in
    if n > 0 && u.[n - 1] = '/' then strip (String.sub u 0 (n - 1)) else u
  in
  strip url

(** Portal base URL: UNSANDBOX_PORTAL_URL (default https://unsandbox.com, no trailing slash).
    Serves the /buy-credit?key= buy credit page. *)
let portal_base =
  let url = try Sys.getenv "UNSANDBOX_PORTAL_URL" with Not_found -> "" in
  let url = if url = "" then "https://unsandbox.com" else url in
  let rec strip u =
    let n = String.length u in
    if n > 0 && u.[n - 1] = '/' then strip (String.sub u 0 (n - 1)) else u
  in
  strip url

(** Default execution timeout in seconds *)
let default_timeout = 300

(** Default TTL for code execution *)
let default_ttl = 60

(** Languages cache TTL in seconds (1 hour) *)
let languages_cache_ttl = 3600

(* ANSI colors *)
let blue = "\x1b[34m"
let red = "\x1b[31m"
let green = "\x1b[32m"
let yellow = "\x1b[33m"
let reset = "\x1b[0m"

(* ============================================================================
   Types
   ============================================================================ *)

(** Execution options for API calls *)
type exec_options = {
  env: (string * string) list;       (** Environment variables *)
  input_files: string list;          (** Input file paths *)
  network_mode: string;              (** "zerotrust" or "semitrusted" *)
  ttl: int;                          (** Execution timeout in seconds *)
  vcpu: int;                         (** vCPU count (1-8) *)
  return_artifacts: bool;            (** Return compiled artifacts *)
}

(** Default execution options *)
let default_exec_options = {
  env = [];
  input_files = [];
  network_mode = "zerotrust";
  ttl = default_ttl;
  vcpu = 1;
  return_artifacts = false;
}

(** Execution result *)
type exec_result = {
  success: bool;
  stdout: string;
  stderr: string;
  exit_code: int;
  job_id: string option;
}

(** Job status *)
type job_status = {
  job_id: string;
  status: string;  (** "pending", "running", "completed", "failed", "timeout", "cancelled" *)
  result: exec_result option;
}

(** Language info *)
type language_info = {
  name: string;
  version: string;
  aliases: string list;
}

(* ============================================================================
   Utility Functions
   ============================================================================ *)

(** Extension to language mapping *)
let ext_to_lang ext =
  match ext with
  | ".py" -> Some "python" | ".js" -> Some "javascript" | ".mjs" -> Some "javascript"
  | ".cjs" -> Some "javascript" | ".ts" -> Some "typescript" | ".rb" -> Some "ruby"
  | ".php" -> Some "php" | ".pl" -> Some "perl" | ".pm" -> Some "perl"
  | ".raku" -> Some "raku" | ".rakumod" -> Some "raku" | ".p6" -> Some "raku"
  | ".pl6" -> Some "raku" | ".sh" -> Some "bash" | ".bash" -> Some "bash"
  | ".r" -> Some "r" | ".R" -> Some "r" | ".lua" -> Some "lua"
  | ".go" -> Some "go" | ".rs" -> Some "rust" | ".c" -> Some "c"
  | ".cpp" -> Some "cpp" | ".cc" -> Some "cpp" | ".cxx" -> Some "cpp"
  | ".java" -> Some "java" | ".kt" -> Some "kotlin" | ".kts" -> Some "kotlin"
  | ".m" -> Some "objc" | ".cs" -> Some "csharp" | ".fs" -> Some "fsharp"
  | ".fsx" -> Some "fsharp" | ".hs" -> Some "haskell" | ".ml" -> Some "ocaml"
  | ".clj" -> Some "clojure" | ".scm" -> Some "scheme" | ".ss" -> Some "scheme"
  | ".erl" -> Some "erlang" | ".ex" -> Some "elixir" | ".exs" -> Some "elixir"
  | ".jl" -> Some "julia" | ".d" -> Some "d" | ".nim" -> Some "nim"
  | ".zig" -> Some "zig" | ".v" -> Some "v" | ".cr" -> Some "crystal"
  | ".dart" -> Some "dart" | ".groovy" -> Some "groovy" | ".f" -> Some "fortran"
  | ".f90" -> Some "fortran" | ".f95" -> Some "fortran" | ".f03" -> Some "fortran"
  | ".f08" -> Some "fortran" | ".lisp" -> Some "commonlisp" | ".cl" -> Some "commonlisp"
  | ".lsp" -> Some "lumbda" | ".cob" -> Some "cobol" | ".cbl" -> Some "cobol"
  | ".tcl" -> Some "tcl" | ".awk" -> Some "awk" | ".pro" -> Some "prolog"
  | ".p" -> Some "prolog" | ".4th" -> Some "forth" | ".forth" -> Some "forth"
  | ".fth" -> Some "forth" | ".ps1" -> Some "powershell"
  | _ -> None

(** Read file contents *)
let read_file filename =
  let ic = open_in filename in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

(** Base64 encode a file using shell command *)
let base64_encode_file filename =
  let cmd = Printf.sprintf "base64 -w0 %s" (Filename.quote filename) in
  let ic = Unix.open_process_in cmd in
  let result = try input_line ic with End_of_file -> "" in
  let _ = Unix.close_process_in ic in
  String.trim result

(** Build input_files JSON from list of filenames *)
let build_input_files_json files =
  if files = [] then ""
  else
    let entries = List.map (fun f ->
      let basename = Filename.basename f in
      let content = base64_encode_file f in
      Printf.sprintf "{\"filename\":\"%s\",\"content\":\"%s\"}" basename content
    ) files in
    ",\"input_files\":[" ^ (String.concat "," entries) ^ "]"

(** Get file extension *)
let get_extension filename =
  try
    let dot_pos = String.rindex filename '.' in
    String.sub filename dot_pos (String.length filename - dot_pos)
  with Not_found -> ""

(** Escape JSON string *)
let escape_json s =
  let buf = Buffer.create (String.length s) in
  String.iter (fun c ->
    match c with
    | '\\' -> Buffer.add_string buf "\\\\"
    | '"' -> Buffer.add_string buf "\\\""
    | '\n' -> Buffer.add_string buf "\\n"
    | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | _ -> Buffer.add_char buf c
  ) s;
  Buffer.contents buf

(** Unescape JSON string *)
let unescape_json s =
  let s = Str.global_replace (Str.regexp "\\\\n") "\n" s in
  let s = Str.global_replace (Str.regexp "\\\\t") "\t" s in
  let s = Str.global_replace (Str.regexp "\\\\\"") "\"" s in
  let s = Str.global_replace (Str.regexp "\\\\\\\\") "\\" s in
  s

(** Extract JSON value - simple regex-based parser *)
let extract_json_value json_str key =
  let pattern = "\"" ^ key ^ "\"[ \t\r\n]*:[ \t\r\n]*\"\\([^\"]*\\)\"" in
  let regex = Str.regexp pattern in
  try
    let _ = Str.search_forward regex json_str 0 in
    Some (Str.matched_group 1 json_str)
  with Not_found -> None

(** Extract JSON integer value *)
let extract_json_int json_str key =
  let pattern = "\"" ^ key ^ "\"[ \t\r\n]*:[ \t\r\n]*\\([0-9]+\\)" in
  let regex = Str.regexp pattern in
  try
    let _ = Str.search_forward regex json_str 0 in
    Some (int_of_string (Str.matched_group 1 json_str))
  with Not_found -> None

(** Get languages cache file path *)
let get_languages_cache_path () =
  let home = try Sys.getenv "HOME" with Not_found -> "." in
  Filename.concat home ".unsandbox/languages.json"

(** Load languages from cache if valid *)
let load_languages_cache () =
  let cache_path = get_languages_cache_path () in
  if Sys.file_exists cache_path then
    try
      let content = read_file cache_path in
      let timestamp = extract_json_int content "timestamp" in
      match timestamp with
      | Some ts ->
        let now = int_of_float (Unix.time ()) in
        if now - ts < languages_cache_ttl then
          Some content
        else
          None
      | None -> None
    with _ -> None
  else
    None

(** Save languages to cache *)
let save_languages_cache languages_json =
  let cache_path = get_languages_cache_path () in
  let cache_dir = Filename.dirname cache_path in
  (try Unix.mkdir cache_dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let timestamp = int_of_float (Unix.time ()) in
  let cache_content = Printf.sprintf "{\"languages\":%s,\"timestamp\":%d}" languages_json timestamp in
  let oc = open_out cache_path in
  output_string oc cache_content;
  close_out oc

(* ============================================================================
   Credentials Management
   ============================================================================ *)

(** Global account index set by --account N CLI flag; -1 means not set *)
let cli_account_index = ref (-1)

(** Global target OS set by --os OS CLI flag; None means not set (API default linux) *)
let cli_os : string option ref = ref None

(** Validate a target OS: "linux" or "freebsd", case-insensitive.
    Returns the lowercase value, or Error with a message naming the value. *)
let normalize_os value =
  match String.lowercase_ascii value with
  | ("linux" | "freebsd") as v -> Ok v
  | _ -> Error (Printf.sprintf "invalid os '%s' (expected linux or freebsd)" value)

(** JSON fragment for "os" in a request body; empty when no OS was given.
    @raise Failure on an invalid OS, before any request is made *)
let os_json = function
  | None -> ""
  | Some value ->
    (match normalize_os value with
     | Ok v -> Printf.sprintf ",\"os\":\"%s\"" v
     | Error msg -> failwith msg)

(** Parse accounts from CSV content, return list of (pk, sk) pairs *)
let parse_accounts_csv content =
  let lines = String.split_on_char '\n' content in
  List.filter_map (fun line ->
    let line = String.trim line in
    if String.length line = 0 || line.[0] = '#' then None
    else
      match String.split_on_char ',' line with
      | pk :: sk :: _ ->
        (* Fields after the secret (labels) are ignored *)
        let pk = String.trim pk and sk = String.trim sk in
        if String.length pk > 8 && String.length sk > 8 then
          Some (pk, sk)
        else None
      | _ -> None
  ) lines

(** Load credentials from a specific CSV path at the given account index *)
let load_csv_at path account_index =
  if Sys.file_exists path then
    try
      let content = read_file path in
      let accounts = parse_accounts_csv content in
      if account_index < List.length accounts then
        Some (List.nth accounts account_index)
      else None
    with _ -> None
  else None

(** Get credentials from config file ~/.unsandbox/accounts.csv *)
let get_credentials_from_file ?(account_index=0) () =
  let home = try Sys.getenv "HOME" with Not_found -> "." in
  let home_csv = Filename.concat home ".unsandbox/accounts.csv" in
  match load_csv_at home_csv account_index with
  | Some _ as r -> r
  | None -> load_csv_at "accounts.csv" account_index

(**
   Get API credentials in priority order:
   1. Function arguments (public_key, secret_key)
   2. --account N (cli_account_index ref) -> accounts.csv row N
   3. Environment variables (UNSANDBOX_PUBLIC_KEY, UNSANDBOX_SECRET_KEY)
   4. ~/.unsandbox/accounts.csv row 0 (or UNSANDBOX_ACCOUNT env)
   5. ./accounts.csv row 0

   @param public_key Optional public key override
   @param secret_key Optional secret key override
   @param account_index Account index in config file (default 0)
   @return (public_key, secret_key) tuple
   @raise Failure if no credentials found
*)
let get_credentials ?public_key ?secret_key ?(account_index=0) () =
  (* Priority 1: Function arguments *)
  match (public_key, secret_key) with
  | (Some pk, Some sk) -> (pk, sk)
  | _ ->
    (* Priority 2: --account N CLI flag overrides env vars *)
    let effective_index = if !cli_account_index >= 0 then !cli_account_index else account_index in
    if !cli_account_index >= 0 then begin
      match get_credentials_from_file ~account_index:effective_index () with
      | Some (pk, sk) -> (pk, sk)
      | None ->
        Printf.fprintf stderr "Error: No credentials found for account index %d in accounts.csv\n" !cli_account_index;
        exit 1
    end else begin
      (* Priority 3: Environment variables *)
      let env_pk = try Some (Sys.getenv "UNSANDBOX_PUBLIC_KEY") with Not_found -> None in
      let env_sk = try Some (Sys.getenv "UNSANDBOX_SECRET_KEY") with Not_found -> None in
      match (env_pk, env_sk) with
      | (Some pk, Some sk) -> (pk, sk)
      | _ ->
        (* Priority 4: ~/.unsandbox/accounts.csv (or UNSANDBOX_ACCOUNT index) *)
        let default_index =
          try int_of_string (String.trim (Sys.getenv "UNSANDBOX_ACCOUNT"))
          with Not_found | Failure _ -> 0
        in
        match get_credentials_from_file ~account_index:default_index () with
        | Some (pk, sk) -> (pk, sk)
        | None ->
          failwith "No credentials found. Set UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY, \
                    or create ~/.unsandbox/accounts.csv, or pass credentials to function."
    end

(* Legacy function for backward compatibility *)
let get_api_keys () =
  try
    get_credentials ()
  with Failure _ ->
    (* Fall back to old API key for backwards compat *)
    let api_key = try Some (Sys.getenv "UNSANDBOX_API_KEY") with Not_found -> None in
    match api_key with
    | Some ak -> (ak, ak)  (* Use same key for both in legacy mode *)
    | None ->
      Printf.fprintf stderr "Error: UNSANDBOX_PUBLIC_KEY and UNSANDBOX_SECRET_KEY not set\n";
      exit 1

let get_api_key () =
  let (public_key, _) = get_api_keys () in
  public_key

(* ============================================================================
   HMAC Authentication
   ============================================================================ *)

(** SHA-256 in pure OCaml (FIPS 180-4). Keeps signing in-process: no
    subprocess ever sees the secret on its command line. *)
let sha256_k = [|
  0x428a2f98; 0x71374491; 0xb5c0fbcf; 0xe9b5dba5; 0x3956c25b; 0x59f111f1; 0x923f82a4; 0xab1c5ed5;
  0xd807aa98; 0x12835b01; 0x243185be; 0x550c7dc3; 0x72be5d74; 0x80deb1fe; 0x9bdc06a7; 0xc19bf174;
  0xe49b69c1; 0xefbe4786; 0x0fc19dc6; 0x240ca1cc; 0x2de92c6f; 0x4a7484aa; 0x5cb0a9dc; 0x76f988da;
  0x983e5152; 0xa831c66d; 0xb00327c8; 0xbf597fc7; 0xc6e00bf3; 0xd5a79147; 0x06ca6351; 0x14292967;
  0x27b70a85; 0x2e1b2138; 0x4d2c6dfc; 0x53380d13; 0x650a7354; 0x766a0abb; 0x81c2c92e; 0x92722c85;
  0xa2bfe8a1; 0xa81a664b; 0xc24b8b70; 0xc76c51a3; 0xd192e819; 0xd6990624; 0xf40e3585; 0x106aa070;
  0x19a4c116; 0x1e376c08; 0x2748774c; 0x34b0bcb5; 0x391c0cb3; 0x4ed8aa4a; 0x5b9cca4f; 0x682e6ff3;
  0x748f82ee; 0x78a5636f; 0x84c87814; 0x8cc70208; 0x90befffa; 0xa4506ceb; 0xbef9a3f7; 0xc67178f2 |]

(** SHA-256 of a byte string; returns the 32-byte raw digest *)
let sha256_raw (msg : string) : string =
  let m32 = 0xFFFFFFFF in
  let rotr x n = ((x lsr n) lor (x lsl (32 - n))) land m32 in
  let len = String.length msg in
  let padlen = let r = (len + 9) mod 64 in if r = 0 then 0 else 64 - r in
  let total = len + 9 + padlen in
  let buf = Bytes.make total '\000' in
  Bytes.blit_string msg 0 buf 0 len;
  Bytes.set buf len '\x80';
  let bitlen = len * 8 in
  for i = 0 to 7 do
    Bytes.set buf (total - 1 - i) (Char.chr ((bitlen lsr (8 * i)) land 0xFF))
  done;
  let h = [| 0x6a09e667; 0xbb67ae85; 0x3c6ef372; 0xa54ff53a;
             0x510e527f; 0x9b05688c; 0x1f83d9ab; 0x5be0cd19 |] in
  let w = Array.make 64 0 in
  for blk = 0 to (total / 64) - 1 do
    let off = blk * 64 in
    for t = 0 to 15 do
      let b i = Char.code (Bytes.get buf (off + 4 * t + i)) in
      w.(t) <- (b 0 lsl 24) lor (b 1 lsl 16) lor (b 2 lsl 8) lor b 3
    done;
    for t = 16 to 63 do
      let x = w.(t - 15) and y = w.(t - 2) in
      let s0 = (rotr x 7) lxor (rotr x 18) lxor (x lsr 3) in
      let s1 = (rotr y 17) lxor (rotr y 19) lxor (y lsr 10) in
      w.(t) <- (w.(t - 16) + s0 + w.(t - 7) + s1) land m32
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3)
    and e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for t = 0 to 63 do
      let s1 = (rotr !e 6) lxor (rotr !e 11) lxor (rotr !e 25) in
      let ch = (!e land !f) lxor ((lnot !e) land m32 land !g) in
      let t1 = (!hh + s1 + ch + sha256_k.(t) + w.(t)) land m32 in
      let s0 = (rotr !a 2) lxor (rotr !a 13) lxor (rotr !a 22) in
      let maj = (!a land !b) lxor (!a land !c) lxor (!b land !c) in
      let t2 = (s0 + maj) land m32 in
      hh := !g; g := !f; f := !e; e := (!d + t1) land m32;
      d := !c; c := !b; b := !a; a := (t1 + t2) land m32
    done;
    h.(0) <- (h.(0) + !a) land m32; h.(1) <- (h.(1) + !b) land m32;
    h.(2) <- (h.(2) + !c) land m32; h.(3) <- (h.(3) + !d) land m32;
    h.(4) <- (h.(4) + !e) land m32; h.(5) <- (h.(5) + !f) land m32;
    h.(6) <- (h.(6) + !g) land m32; h.(7) <- (h.(7) + !hh) land m32
  done;
  let out = Bytes.create 32 in
  Array.iteri (fun i v ->
    for j = 0 to 3 do
      Bytes.set out (4 * i + j) (Char.chr ((v lsr (24 - 8 * j)) land 0xFF))
    done) h;
  Bytes.to_string out

(** HMAC-SHA256 (RFC 2104), computed in-process; returns lowercase hex *)
let hmac_sha256 secret message =
  let key = if String.length secret > 64 then sha256_raw secret else secret in
  let key = key ^ String.make (64 - String.length key) '\000' in
  let xor_key pad = String.map (fun c -> Char.chr (Char.code c lxor pad)) key in
  let inner = sha256_raw (xor_key 0x36 ^ message) in
  let mac = sha256_raw (xor_key 0x5c ^ inner) in
  String.concat "" (List.init 32 (fun i -> Printf.sprintf "%02x" (Char.code mac.[i])))

(**
   Generate HMAC-SHA256 signature for API request.

   Signature = HMAC-SHA256(secret_key, "timestamp:METHOD:path:body")
*)
let make_signature secret_key timestamp method_ path body =
  (* The server verifies against the request path without the query string
     (conn.request_path), so sign only the part before '?'. *)
  let path = match String.index_opt path '?' with
    | Some i -> String.sub path 0 i
    | None -> path in
  let message = Printf.sprintf "%s:%s:%s:%s" timestamp method_ path body in
  hmac_sha256 secret_key message

(** Build authentication headers for HTTP request *)
let build_auth_headers public_key secret_key method_ path body =
  let timestamp = string_of_int (int_of_float (Unix.time ())) in
  let signature = make_signature secret_key timestamp method_ path body in
  Printf.sprintf " -H 'Authorization: Bearer %s' -H 'X-Timestamp: %s' -H 'X-Signature: %s'"
    public_key timestamp signature

(** Check for clock drift errors in API response *)
let check_clock_drift response =
  let response_lower = String.lowercase_ascii response in
  let contains_substring s sub =
    try
      let _ = Str.search_forward (Str.regexp_string sub) s 0 in
      true
    with Not_found -> false
  in
  let has_timestamp = contains_substring response_lower "timestamp" in
  let has_401 = contains_substring response_lower "401" in
  let has_expired = contains_substring response_lower "expired" in
  let has_invalid = contains_substring response_lower "invalid" in
  let has_error = has_401 || has_expired || has_invalid in

  if has_timestamp && has_error then begin
    Printf.fprintf stderr "%sError: Request timestamp expired (must be within 5 minutes of server time)%s\n" red reset;
    Printf.fprintf stderr "%sYour computer's clock may have drifted.\n" yellow;
    Printf.fprintf stderr "Check your system time and sync with NTP if needed:\n";
    Printf.fprintf stderr "  Linux:   sudo ntpdate -s time.nist.gov\n";
    Printf.fprintf stderr "  macOS:   sudo sntp -sS time.apple.com\n";
    Printf.fprintf stderr "  Windows: w32tm /resync%s\n" reset;
    exit 1
  end

(* ============================================================================
   HTTP status handling: 402 (credit required) and 429 (rate limited)
   ============================================================================ *)

(** Raised on HTTP 402 (payment / credit required) and 429 (rate limited).
    [message] is our API's message (else error, else "HTTP <status>"),
    [url] a top-up link (buy_credit_url, fund.card_url or topup_url) and
    [retry_after] seconds to wait on 429 (Retry-After header, else
    ceil(retry_after_s)). *)
exception Api_error of {
  status : int;
  message : string;
  url : string option;
  retry_after : int option;
}

(** Human stderr lines for an [Api_error] (CLI paths) *)
let api_error_lines status message url retry_after =
  let lines = [Printf.sprintf "Error: %s" message] in
  let lines = match url with
    | Some u -> lines @ [Printf.sprintf "Top up credit: %s" u]
    | None -> lines in
  match retry_after with
  | Some n when status = 429 -> lines @ [Printf.sprintf "Retry after %ds" n]
  | _ -> lines

(** Read everything from a channel, byte for byte *)
let read_channel ic =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input ic chunk 0 (Bytes.length chunk) in
    if n > 0 then begin Buffer.add_subbytes buf chunk 0 n; loop () end
  in
  loop ();
  Buffer.contents buf

(** Write [data] to a fresh, unguessable, owner-only (0600) temp file *)
let write_private_temp prefix suffix data =
  let path = Filename.temp_file prefix suffix in
  let oc = open_out_gen [Open_wronly; Open_trunc; Open_binary] 0o600 path in
  output_string oc data;
  close_out oc;
  path

(** Last integer Retry-After header in a curl -D header dump *)
let parse_retry_after_header headers =
  let re = Str.regexp_case_fold "^retry-after:[ \t]*\\([0-9]+\\)" in
  let rec scan pos acc =
    match (try Some (Str.search_forward re headers pos) with Not_found -> None) with
    | Some p ->
      let v = int_of_string_opt (Str.matched_group 1 headers) in
      scan (p + 1) (match v with Some _ -> v | None -> acc)
    | None -> acc
  in
  scan 0 None

(** Extract a JSON number (integer or decimal) *)
let extract_json_number json_str key =
  let re = Str.regexp ("\"" ^ key ^ "\"[ \t\r\n]*:[ \t\r\n]*\\([0-9]+\\(\\.[0-9]+\\)?\\)") in
  try
    let _ = Str.search_forward re json_str 0 in
    float_of_string_opt (Str.matched_group 1 json_str)
  with Not_found -> None

(** [error] codes that mark an HTTP 403 as a credit (payment) error *)
let credit_required_errors =
  ["credit_required"; "out_of_credit"; "payment_required"; "insufficient_credit"]

(** HTTP 402, 429, or a 403 whose body says credit is required (an [error]
    in [credit_required_errors], or a buy_credit_url / fund.card_url /
    topup_url link). *)
let is_payment_rate status body =
  if status = 402 || status = 429 then true
  else if status <> 403 then false
  else
    (match extract_json_value body "error" with
     | Some e when List.mem e credit_required_errors -> true
     | _ -> false)
    || List.exists (fun k ->
         match extract_json_value body k with
         | Some v -> String.trim v <> ""
         | None -> false) ["buy_credit_url"; "card_url"; "topup_url"]

(** Raise [Api_error] on HTTP 402 / credit-403 / 429; any other status passes through *)
let check_http_limits status body headers =
  if is_payment_rate status body then begin
    let first keys =
      List.fold_left (fun acc k ->
        match acc with
        | Some _ -> acc
        | None ->
          (match extract_json_value body k with
           | Some v when String.trim v <> "" -> Some (unescape_json v)
           | _ -> None)) None keys in
    let message = match first ["message"; "error"] with
      | Some m -> m
      | None -> Printf.sprintf "HTTP %d" status in
    (* card_url lives under "fund"; our flat extractor finds it there *)
    let url = first ["buy_credit_url"; "card_url"; "topup_url"] in
    let retry_after =
      if status <> 429 then None
      else match parse_retry_after_header headers with
        | Some n -> Some n
        | None ->
          (match extract_json_number body "retry_after_s" with
           | Some f -> Some (int_of_float (ceil f))
           | None ->
             (match extract_json_number body "retry_after" with
              | Some f -> Some (int_of_float (ceil f))
              | None -> None)) in
    raise (Api_error { status; message; url; retry_after })
  end

(** Run curl with [args] (everything after "curl -s"); [data] is sent with
    --data-binary from a private temp file. Captures the status code via -w
    and response headers via -D, then raises [Api_error] on 402 / 429.
    Never follows redirects (no -L). Returns (status, body). *)
let curl_request ?data args =
  let hdr_file = Filename.temp_file "un_ocaml_resp" ".hdr" in
  let data_file = match data with
    | Some d -> Some (write_private_temp "un_ocaml_body" ".dat" d)
    | None -> None in
  let data_arg = match data_file with
    | Some p -> " --data-binary @" ^ Filename.quote p
    | None -> "" in
  let cmd = Printf.sprintf "curl -s --connect-timeout 30 --max-time 120 -D %s -w '\\n%%{http_code}'%s%s"
    (Filename.quote hdr_file) args data_arg in
  let ic = Unix.open_process_in cmd in
  let output = read_channel ic in
  let _ = Unix.close_process_in ic in
  let headers = try read_file hdr_file with _ -> "" in
  (try Sys.remove hdr_file with _ -> ());
  (match data_file with Some p -> (try Sys.remove p with _ -> ()) | None -> ());
  let (body, status) = match String.rindex_opt output '\n' with
    | Some i ->
      (String.sub output 0 i,
       (try int_of_string (String.trim (String.sub output (i + 1) (String.length output - i - 1)))
        with _ -> 0))
    | None -> ("", (try int_of_string (String.trim output) with _ -> 0)) in
  check_http_limits status body headers;
  (status, body)

(* ============================================================================
   HTTP Client
   ============================================================================ *)

(** Make authenticated POST request to API *)
let api_post ?public_key ?secret_key endpoint json =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "POST" endpoint json in
  let (_, output) = curl_request ~data:json
    (Printf.sprintf " -X POST %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
  check_clock_drift output;
  output

(** Make authenticated GET request to API *)
let api_get ?public_key ?secret_key endpoint =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "GET" endpoint "" in
  let (_, output) = curl_request (Printf.sprintf " %s%s%s" api_base endpoint auth_headers) in
  check_clock_drift output;
  output

(** Make authenticated DELETE request to API *)
let api_delete ?public_key ?secret_key endpoint =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "DELETE" endpoint "" in
  let (_, output) = curl_request (Printf.sprintf " -X DELETE %s%s%s" api_base endpoint auth_headers) in
  check_clock_drift output;
  output

(** Result type for sudo challenge operations *)
type sudo_result = SudoSuccess of string | SudoError of string | SudoCancelled

(** Handle 428 sudo OTP challenge - prompts user for OTP and retries the request *)
let handle_sudo_challenge response method_ endpoint body =
  let challenge_id = extract_json_value response "challenge_id" in

  Printf.fprintf stderr "%sConfirmation required. Check your email for a one-time code.%s\n" yellow reset;
  Printf.fprintf stderr "Enter OTP: ";
  flush stderr;

  let otp_raw = try input_line stdin with End_of_file -> "" in
  let otp = String.trim otp_raw in

  if otp = "" then begin
    Printf.fprintf stderr "%sError: Operation cancelled%s\n" red reset;
    SudoCancelled
  end else begin
    (* Retry the request with sudo headers *)
    let (pk, sk) = get_credentials () in
    let auth_headers = build_auth_headers pk sk method_ endpoint body in

    let sudo_headers = Printf.sprintf " -H 'X-Sudo-OTP: %s'" otp in
    let challenge_header = match challenge_id with
      | Some cid -> Printf.sprintf " -H 'X-Sudo-Challenge: %s'" cid
      | None -> ""
    in

    let (_, retry_output) = match method_ with
      | "DELETE" ->
        curl_request (Printf.sprintf " -X DELETE %s%s%s%s%s" api_base endpoint auth_headers sudo_headers challenge_header)
      | "POST" ->
        curl_request ~data:body
          (Printf.sprintf " -X POST %s%s -H 'Content-Type: application/json'%s%s%s"
             api_base endpoint auth_headers sudo_headers challenge_header)
      | _ ->
        curl_request (Printf.sprintf " %s%s%s%s%s" api_base endpoint auth_headers sudo_headers challenge_header)
    in

    let contains_error s =
      try let _ = Str.search_forward (Str.regexp_string "\"error\"") s 0 in true
      with Not_found -> false
    in

    if not (contains_error retry_output) then
      SudoSuccess retry_output
    else
      SudoError retry_output
  end

(** Make authenticated DELETE request with 428 handling *)
let api_delete_with_sudo ?public_key ?secret_key endpoint =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "DELETE" endpoint "" in
  let (http_code, body) = curl_request (Printf.sprintf " -X DELETE %s%s%s" api_base endpoint auth_headers) in

  check_clock_drift body;

  if http_code = 428 then
    handle_sudo_challenge body "DELETE" endpoint ""
  else
    SudoSuccess body

(** Make authenticated POST request with 428 handling *)
let api_post_with_sudo ?public_key ?secret_key endpoint json =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "POST" endpoint json in
  let (http_code, body) = curl_request ~data:json
    (Printf.sprintf " -X POST %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in

  check_clock_drift body;

  if http_code = 428 then
    handle_sudo_challenge body "POST" endpoint json
  else
    SudoSuccess body

(* ============================================================================
   Library API - Core Execution Functions
   ============================================================================ *)

(**
   Execute code synchronously and return results.

   @param language Programming language (python, javascript, go, rust, etc.)
   @param code Source code to execute
   @param opts Execution options (optional)
   @param public_key API public key (optional if env vars set)
   @param secret_key API secret key (optional if env vars set)
   @return Execution result

   @example
   {[
     let result = execute "python" "print('Hello')" () in
     print_endline result.stdout
   ]}
*)
let execute ?public_key ?secret_key ?(opts=default_exec_options) ?os language code =
  let os_json = os_json os in
  let env_json = if opts.env = [] then ""
    else ",\"env\":{" ^ (String.concat "," (List.map (fun (k, v) ->
      Printf.sprintf "\"%s\":\"%s\"" k (escape_json v)) opts.env)) ^ "}"
  in
  let input_files_json = build_input_files_json opts.input_files in
  let artifacts_json = if opts.return_artifacts then ",\"return_artifacts\":true" else "" in
  let network_json = Printf.sprintf ",\"network\":\"%s\"" opts.network_mode in
  let vcpu_json = Printf.sprintf ",\"vcpu\":%d" opts.vcpu in
  let ttl_json = Printf.sprintf ",\"ttl\":%d" opts.ttl in

  let json = Printf.sprintf "{\"language\":\"%s\",\"code\":\"%s\"%s%s%s%s%s%s%s}"
    language (escape_json code) env_json input_files_json artifacts_json network_json vcpu_json ttl_json os_json in

  let response = api_post ?public_key ?secret_key "/execute" json in

  let stdout_val = match extract_json_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_json_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_json_int response "exit_code" with Some i -> i | None -> 0 in
  let job_id = extract_json_value response "job_id" in

  { success = (exit_code = 0); stdout = stdout_val; stderr = stderr_val; exit_code; job_id }

(**
   Execute code asynchronously. Returns immediately with job_id for polling.

   @param language Programming language
   @param code Source code to execute
   @param opts Execution options (optional)
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Job status with job_id

   @example
   {[
     let job = execute_async "python" long_code () in
     let result = wait job.job_id () in
     print_endline result.stdout
   ]}
*)
let execute_async ?public_key ?secret_key ?(opts=default_exec_options) ?os language code =
  let os_json = os_json os in
  let env_json = if opts.env = [] then ""
    else ",\"env\":{" ^ (String.concat "," (List.map (fun (k, v) ->
      Printf.sprintf "\"%s\":\"%s\"" k (escape_json v)) opts.env)) ^ "}"
  in
  let input_files_json = build_input_files_json opts.input_files in
  let artifacts_json = if opts.return_artifacts then ",\"return_artifacts\":true" else "" in
  let network_json = Printf.sprintf ",\"network\":\"%s\"" opts.network_mode in
  let vcpu_json = Printf.sprintf ",\"vcpu\":%d" opts.vcpu in
  let ttl_json = Printf.sprintf ",\"ttl\":%d" opts.ttl in

  let json = Printf.sprintf "{\"language\":\"%s\",\"code\":\"%s\"%s%s%s%s%s%s%s}"
    language (escape_json code) env_json input_files_json artifacts_json network_json vcpu_json ttl_json os_json in

  let response = api_post ?public_key ?secret_key "/execute/async" json in

  let job_id = match extract_json_value response "job_id" with Some s -> s | None -> "" in
  let status = match extract_json_value response "status" with Some s -> s | None -> "pending" in

  { job_id; status; result = None }

(**
   Execute code with automatic language detection from shebang.

   @param code Source code with shebang (e.g., #!/usr/bin/env python3)
   @param opts Execution options (optional)
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Execution result
*)
let run ?public_key ?secret_key ?(opts=default_exec_options) code =
  let endpoint = Printf.sprintf "/run?ttl=%d&network_mode=%s" opts.ttl opts.network_mode in
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "POST" endpoint code in
  let (_, response) = curl_request ~data:code
    (Printf.sprintf " -X POST %s%s -H 'Content-Type: text/plain'%s" api_base endpoint auth_headers) in
  check_clock_drift response;

  let stdout_val = match extract_json_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_json_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_json_int response "exit_code" with Some i -> i | None -> 0 in
  let job_id = extract_json_value response "job_id" in

  { success = (exit_code = 0); stdout = stdout_val; stderr = stderr_val; exit_code; job_id }

(**
   Execute code asynchronously with automatic language detection.

   @param code Source code with shebang
   @param opts Execution options (optional)
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Job status with job_id
*)
let run_async ?public_key ?secret_key ?(opts=default_exec_options) code =
  let endpoint = Printf.sprintf "/run/async?ttl=%d&network_mode=%s" opts.ttl opts.network_mode in
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "POST" endpoint code in
  let (_, response) = curl_request ~data:code
    (Printf.sprintf " -X POST %s%s -H 'Content-Type: text/plain'%s" api_base endpoint auth_headers) in
  check_clock_drift response;

  let job_id = match extract_json_value response "job_id" with Some s -> s | None -> "" in
  let status = match extract_json_value response "status" with Some s -> s | None -> "pending" in

  { job_id; status; result = None }

(* ============================================================================
   Library API - Job Management
   ============================================================================ *)

(** Polling delays (ms) - exponential backoff *)
let poll_delays = [|300; 450; 700; 900; 650; 1600; 2000|]

(**
   Get job status and results.

   @param job_id Job ID from execute_async or run_async
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Job status
*)
let get_job ?public_key ?secret_key job_id =
  let response = api_get ?public_key ?secret_key (Printf.sprintf "/jobs/%s" job_id) in

  let status = match extract_json_value response "status" with Some s -> s | None -> "unknown" in
  let result = if status = "completed" || status = "failed" then
    let stdout_val = match extract_json_value response "stdout" with Some s -> unescape_json s | None -> "" in
    let stderr_val = match extract_json_value response "stderr" with Some s -> unescape_json s | None -> "" in
    let exit_code = match extract_json_int response "exit_code" with Some i -> i | None -> 0 in
    Some { success = (exit_code = 0); stdout = stdout_val; stderr = stderr_val; exit_code; job_id = Some job_id }
  else None in

  { job_id; status; result }

(**
   Wait for job completion with exponential backoff polling.

   @param job_id Job ID from execute_async or run_async
   @param max_polls Maximum number of poll attempts (default 100)
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Final execution result
   @raise Failure if max polls exceeded or job failed
*)
let wait ?public_key ?secret_key ?(max_polls=100) job_id =
  let terminal_states = ["completed"; "failed"; "timeout"; "cancelled"] in

  let rec poll i =
    if i >= max_polls then
      failwith (Printf.sprintf "Max polls (%d) exceeded for job %s" max_polls job_id)
    else begin
      let delay_idx = min i (Array.length poll_delays - 1) in
      Unix.sleepf (float_of_int poll_delays.(delay_idx) /. 1000.0);

      let job = get_job ?public_key ?secret_key job_id in
      if List.mem job.status terminal_states then
        match job.result with
        | Some result -> result
        | None -> { success = false; stdout = ""; stderr = ""; exit_code = 1; job_id = Some job_id }
      else
        poll (i + 1)
    end
  in
  poll 0

(**
   Cancel a running job.

   @param job_id Job ID to cancel
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Partial result with output collected before cancellation
*)
let cancel_job ?public_key ?secret_key job_id =
  let response = api_delete ?public_key ?secret_key (Printf.sprintf "/jobs/%s" job_id) in

  let stdout_val = match extract_json_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_json_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_json_int response "exit_code" with Some i -> i | None -> 137 in

  { success = false; stdout = stdout_val; stderr = stderr_val; exit_code; job_id = Some job_id }

(**
   List all active jobs for this API key.

   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return List of job status records
*)
let list_jobs ?public_key ?secret_key () =
  let response = api_get ?public_key ?secret_key "/jobs" in
  (* Return raw response for now - proper parsing would require JSON library *)
  response

(* ============================================================================
   Library API - Image Generation
   ============================================================================ *)

(**
   Generate images from text prompt.

   @param prompt Text description of the image to generate
   @param model Model to use (optional)
   @param size Image size (default "1024x1024")
   @param quality "standard" or "hd" (default "standard")
   @param n Number of images to generate (default 1)
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return JSON response with images
*)
let image ?public_key ?secret_key ?(model="") ?(size="1024x1024") ?(quality="standard") ?(n=1) prompt =
  let model_json = if model = "" then "" else Printf.sprintf ",\"model\":\"%s\"" model in
  let json = Printf.sprintf "{\"prompt\":\"%s\",\"size\":\"%s\",\"quality\":\"%s\",\"n\":%d%s}"
    (escape_json prompt) size quality n model_json in

  api_post ?public_key ?secret_key "/image" json

(* ============================================================================
   Library API - Languages
   ============================================================================ *)

(**
   Get list of supported programming languages.
   Uses cached data if available and not expired (1 hour TTL).

   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return JSON response with languages list
*)
let languages ?public_key ?secret_key () =
  match load_languages_cache () with
  | Some cached -> cached
  | None ->
    let response = api_get ?public_key ?secret_key "/languages" in
    (* Extract and cache the languages array *)
    let langs_pattern = "\"languages\":\\s*\\[\\([^]]*\\)\\]" in
    let langs_regex = Str.regexp langs_pattern in
    (try
      let _ = Str.search_forward langs_regex response 0 in
      let langs_str = Str.matched_group 1 response in
      let languages_json = "[" ^ langs_str ^ "]" in
      save_languages_cache languages_json
    with Not_found -> ());
    response

(* ============================================================================
   Client Module
   ============================================================================ *)

(**
   Client module with stored credentials for convenient API access.

   @example
   {[
     let client = Client.create ~public_key:"unsb-pk-..." ~secret_key:"unsb-sk-..." () in
     let result = Client.execute client "python" "print('Hello')" in
     print_endline result.stdout
   ]}
*)
module Client = struct
  (** Client type with stored credentials *)
  type t = {
    public_key: string;
    secret_key: string;
  }

  (**
     Create a new client with credentials.

     @param public_key API public key (optional - uses env/config if not provided)
     @param secret_key API secret key (optional - uses env/config if not provided)
     @param account_index Account index in config file (default 0)
     @return Client instance
  *)
  let create ?public_key ?secret_key ?(account_index=0) () =
    let (pk, sk) = get_credentials ?public_key ?secret_key ~account_index () in
    { public_key = pk; secret_key = sk }

  (** Execute code synchronously *)
  let execute client ?opts language code =
    execute ~public_key:client.public_key ~secret_key:client.secret_key ?opts language code

  (** Execute code asynchronously *)
  let execute_async client ?opts language code =
    execute_async ~public_key:client.public_key ~secret_key:client.secret_key ?opts language code

  (** Execute with auto-detect language *)
  let run client ?opts code =
    run ~public_key:client.public_key ~secret_key:client.secret_key ?opts code

  (** Execute async with auto-detect language *)
  let run_async client ?opts code =
    run_async ~public_key:client.public_key ~secret_key:client.secret_key ?opts code

  (** Get job status *)
  let get_job client job_id =
    get_job ~public_key:client.public_key ~secret_key:client.secret_key job_id

  (** Wait for job completion *)
  let wait client ?max_polls job_id =
    wait ~public_key:client.public_key ~secret_key:client.secret_key ?max_polls job_id

  (** Cancel a job *)
  let cancel_job client job_id =
    cancel_job ~public_key:client.public_key ~secret_key:client.secret_key job_id

  (** List active jobs *)
  let list_jobs client =
    list_jobs ~public_key:client.public_key ~secret_key:client.secret_key ()

  (** Generate image *)
  let image client ?model ?size ?quality ?n prompt =
    image ~public_key:client.public_key ~secret_key:client.secret_key ?model ?size ?quality ?n prompt

  (** Get supported languages *)
  let languages client =
    languages ~public_key:client.public_key ~secret_key:client.secret_key ()
end

(* ============================================================================
   Library API - Sessions (9)
   ============================================================================ *)

(** SDK version *)
let sdk_version = "4.4.0"

(** Return the SDK version *)
let version () = sdk_version

(** Check API health *)
let health_check () =
  let cmd = Printf.sprintf
      "curl -s --connect-timeout 10 --max-time 10 -o /dev/null -w '%%{http_code}' %s"
      (Filename.quote (api_base ^ "/health")) in
  let ic = Unix.open_process_in cmd in
  let status = try input_line ic with End_of_file -> "0" in
  let _ = Unix.close_process_in ic in
  String.trim status = "200"

(** Generate HMAC-SHA256 signature *)
let hmac_sign secret message = hmac_sha256 secret message

(** Detect language from filename *)
let detect_language filename =
  let ext = get_extension filename in
  ext_to_lang ext

(** List all sessions *)
let session_list ?public_key ?secret_key () =
  api_get ?public_key ?secret_key "/sessions"

(** Get session details *)
let session_get ?public_key ?secret_key session_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/sessions/%s" session_id)

(** Create a new session *)
let session_create ?public_key ?secret_key ?(shell="bash") ?network ?vcpu ?os () =
  let os_json = os_json os in
  let network_json = match network with Some n -> Printf.sprintf ",\"network\":\"%s\"" n | None -> "" in
  let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
  let json = Printf.sprintf "{\"shell\":\"%s\"%s%s%s}" shell network_json vcpu_json os_json in
  let response = api_post ?public_key ?secret_key "/sessions" json in
  extract_json_value response "id"

(** Destroy a session *)
let session_destroy ?public_key ?secret_key session_id =
  let response = api_delete ?public_key ?secret_key (Printf.sprintf "/sessions/%s" session_id) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Freeze a session *)
let session_freeze ?public_key ?secret_key session_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/freeze" session_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unfreeze a session *)
let session_unfreeze ?public_key ?secret_key session_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/unfreeze" session_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Boost session resources *)
let session_boost ?public_key ?secret_key session_id vcpu =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let json = Printf.sprintf "{\"vcpu\":%d}" vcpu in
  let endpoint = Printf.sprintf "/sessions/%s" session_id in
  let auth_headers = build_auth_headers pk sk "PATCH" endpoint json in
  let (_, response) = curl_request ~data:json
    (Printf.sprintf " -X PATCH %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unboost session *)
let session_unboost ?public_key ?secret_key session_id =
  session_boost ?public_key ?secret_key session_id 1

(** Execute a command in a session *)
let session_execute ?public_key ?secret_key session_id command =
  let json = Printf.sprintf "{\"command\":\"%s\"}" (escape_json command) in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/execute" session_id) json in
  let stdout_val = match extract_json_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_json_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_json_int response "exit_code" with Some i -> i | None -> 0 in
  { success = (exit_code = 0); stdout = stdout_val; stderr = stderr_val; exit_code; job_id = None }

(* ============================================================================
   Library API - Services (17)
   ============================================================================ *)

(** List all services *)
let service_list ?public_key ?secret_key () =
  api_get ?public_key ?secret_key "/services"

(** Get service details *)
let service_get ?public_key ?secret_key service_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/services/%s" service_id)

(** Create a new service *)
let service_create ?public_key ?secret_key name ?ports ?bootstrap ?network ?vcpu ?os () =
  let os_json = os_json os in
  let ports_json = match ports with Some p -> Printf.sprintf ",\"ports\":[%s]" p | None -> "" in
  let bootstrap_json = match bootstrap with Some b -> Printf.sprintf ",\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
  let network_json = match network with Some n -> Printf.sprintf ",\"network\":\"%s\"" n | None -> "" in
  let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
  let json = Printf.sprintf "{\"name\":\"%s\"%s%s%s%s%s}" (escape_json name) ports_json bootstrap_json network_json vcpu_json os_json in
  let response = api_post ?public_key ?secret_key "/services" json in
  extract_json_value response "id"

(** Destroy a service *)
let service_destroy ?public_key ?secret_key service_id =
  match api_delete_with_sudo ?public_key ?secret_key (Printf.sprintf "/services/%s" service_id) with
  | SudoSuccess _ -> true
  | _ -> false

(** Freeze a service *)
let service_freeze ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/freeze" service_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unfreeze a service *)
let service_unfreeze ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/unfreeze" service_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Lock a service *)
let service_lock ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/lock" service_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unlock a service *)
let service_unlock ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/unlock" service_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Set unfreeze-on-demand for a service *)
let service_set_unfreeze_on_demand ?public_key ?secret_key service_id enabled =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let enabled_str = if enabled then "true" else "false" in
  let json = Printf.sprintf "{\"unfreeze_on_demand\":%s}" enabled_str in
  let endpoint = Printf.sprintf "/services/%s" service_id in
  let auth_headers = build_auth_headers pk sk "PATCH" endpoint json in
  let (_, response) = curl_request ~data:json
    (Printf.sprintf " -X PATCH %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Redeploy a service *)
let service_redeploy ?public_key ?secret_key service_id ?bootstrap () =
  let bootstrap_json = match bootstrap with Some b -> Printf.sprintf "\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
  let json = "{" ^ bootstrap_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/redeploy" service_id) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Get service logs *)
let service_logs ?public_key ?secret_key ?(all_logs=false) service_id =
  let endpoint = if all_logs
    then Printf.sprintf "/services/%s/logs?all=true" service_id
    else Printf.sprintf "/services/%s/logs" service_id
  in
  api_get ?public_key ?secret_key endpoint

(** Execute a command in a service *)
let service_execute ?public_key ?secret_key ?timeout_ms service_id command =
  let timeout_json = match timeout_ms with Some t -> Printf.sprintf ",\"timeout_ms\":%d" t | None -> "" in
  let json = Printf.sprintf "{\"command\":\"%s\"%s}" (escape_json command) timeout_json in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/execute" service_id) json in
  let stdout_val = match extract_json_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_json_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_json_int response "exit_code" with Some i -> i | None -> 0 in
  { success = (exit_code = 0); stdout = stdout_val; stderr = stderr_val; exit_code; job_id = None }

(** Get service environment vault *)
let service_env_get_lib ?public_key ?secret_key service_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/services/%s/env" service_id)

(** Set service environment vault *)
let service_env_set_lib ?public_key ?secret_key service_id env_content =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let endpoint = Printf.sprintf "/services/%s/env" service_id in
  let auth_headers = build_auth_headers pk sk "PUT" endpoint env_content in
  let (code, _) = curl_request ~data:env_content
    (Printf.sprintf " -X PUT %s%s -H 'Content-Type: text/plain'%s" api_base endpoint auth_headers) in
  code >= 200 && code < 300

(** Delete service environment vault *)
let service_env_delete_lib ?public_key ?secret_key service_id =
  let response = api_delete ?public_key ?secret_key (Printf.sprintf "/services/%s/env" service_id) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Export service environment vault *)
let service_env_export_lib ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/env/export" service_id) "{}" in
  match extract_json_value response "content" with
  | Some content -> unescape_json content
  | None -> ""

(** Resize a service *)
let service_resize ?public_key ?secret_key service_id vcpu =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let json = Printf.sprintf "{\"vcpu\":%d}" vcpu in
  let endpoint = Printf.sprintf "/services/%s" service_id in
  let auth_headers = build_auth_headers pk sk "PATCH" endpoint json in
  let (_, response) = curl_request ~data:json
    (Printf.sprintf " -X PATCH %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(* ============================================================================
   Library API - Snapshots (9)
   ============================================================================ *)

(** List all snapshots *)
let snapshot_list ?public_key ?secret_key () =
  api_get ?public_key ?secret_key "/snapshots"

(** Get snapshot details *)
let snapshot_get ?public_key ?secret_key snapshot_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/snapshots/%s" snapshot_id)

(** Create a snapshot of a session *)
let snapshot_session ?public_key ?secret_key ?name ?(hot=false) session_id =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"," (escape_json n) | None -> "" in
  let hot_json = if hot then "\"hot\":true" else "\"hot\":false" in
  let json = "{" ^ name_json ^ hot_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/snapshot" session_id) json in
  extract_json_value response "id"

(** Create a snapshot of a service *)
let snapshot_service ?public_key ?secret_key ?name ?(hot=false) service_id =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"," (escape_json n) | None -> "" in
  let hot_json = if hot then "\"hot\":true" else "\"hot\":false" in
  let json = "{" ^ name_json ^ hot_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/snapshot" service_id) json in
  extract_json_value response "id"

(** Restore from a snapshot *)
let snapshot_restore ?public_key ?secret_key snapshot_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/restore" snapshot_id) "{}" in
  extract_json_value response "id"

(** Delete a snapshot *)
let snapshot_delete ?public_key ?secret_key snapshot_id =
  match api_delete_with_sudo ?public_key ?secret_key (Printf.sprintf "/snapshots/%s" snapshot_id) with
  | SudoSuccess _ -> true
  | _ -> false

(** Lock a snapshot *)
let snapshot_lock ?public_key ?secret_key snapshot_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/lock" snapshot_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unlock a snapshot *)
let snapshot_unlock ?public_key ?secret_key snapshot_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/unlock" snapshot_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Clone a snapshot to create a new session or service *)
let snapshot_clone ?public_key ?secret_key snapshot_id ~clone_type ?name ?ports ?shell () =
  let type_json = Printf.sprintf "\"type\":\"%s\"" clone_type in
  let name_json = match name with Some n -> Printf.sprintf ",\"name\":\"%s\"" (escape_json n) | None -> "" in
  let ports_json = match ports with Some p -> Printf.sprintf ",\"ports\":[%s]" p | None -> "" in
  let shell_json = match shell with Some s -> Printf.sprintf ",\"shell\":\"%s\"" s | None -> "" in
  let json = "{" ^ type_json ^ name_json ^ ports_json ^ shell_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/clone" snapshot_id) json in
  extract_json_value response "id"

(* ============================================================================
   Library API - Images (13)
   ============================================================================ *)

(** List images *)
let image_list ?public_key ?secret_key ?filter () =
  let endpoint = match filter with Some f -> Printf.sprintf "/images?filter=%s" f | None -> "/images" in
  api_get ?public_key ?secret_key endpoint

(** Get image details *)
let image_get ?public_key ?secret_key image_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/images/%s" image_id)

(** Publish an image *)
let image_publish ?public_key ?secret_key source_type source_id ?name ?description () =
  let name_json = match name with Some n -> Printf.sprintf ",\"name\":\"%s\"" (escape_json n) | None -> "" in
  let desc_json = match description with Some d -> Printf.sprintf ",\"description\":\"%s\"" (escape_json d) | None -> "" in
  let json = Printf.sprintf "{\"source_type\":\"%s\",\"source_id\":\"%s\"%s%s}" source_type source_id name_json desc_json in
  let response = api_post ?public_key ?secret_key "/images/publish" json in
  extract_json_value response "id"

(** Delete an image *)
let image_delete ?public_key ?secret_key image_id =
  match api_delete_with_sudo ?public_key ?secret_key (Printf.sprintf "/images/%s" image_id) with
  | SudoSuccess _ -> true
  | _ -> false

(** Lock an image *)
let image_lock ?public_key ?secret_key image_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/lock" image_id) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unlock an image *)
let image_unlock ?public_key ?secret_key image_id =
  match api_post_with_sudo ?public_key ?secret_key (Printf.sprintf "/images/%s/unlock" image_id) "{}" with
  | SudoSuccess _ -> true
  | _ -> false

(** Set image visibility *)
let image_set_visibility ?public_key ?secret_key image_id visibility =
  let json = Printf.sprintf "{\"visibility\":\"%s\"}" visibility in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/visibility" image_id) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Grant access to an image *)
let image_grant_access ?public_key ?secret_key image_id trusted_api_key =
  let json = Printf.sprintf "{\"api_key\":\"%s\"}" trusted_api_key in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/access/grant" image_id) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Revoke access to an image *)
let image_revoke_access ?public_key ?secret_key image_id trusted_api_key =
  let json = Printf.sprintf "{\"api_key\":\"%s\"}" trusted_api_key in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/access/revoke" image_id) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** List trusted API keys for an image *)
let image_list_trusted ?public_key ?secret_key image_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/images/%s/access" image_id)

(** Transfer image ownership *)
let image_transfer ?public_key ?secret_key image_id to_api_key =
  let json = Printf.sprintf "{\"to_api_key\":\"%s\"}" to_api_key in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/transfer" image_id) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Spawn a service from an image *)
let image_spawn ?public_key ?secret_key image_id ?name ?ports ?bootstrap ?network () =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"" (escape_json n) | None -> "" in
  let ports_json = match ports with Some p -> Printf.sprintf "%s\"ports\":[%s]" (if name_json <> "" then "," else "") p | None -> "" in
  let bootstrap_json = match bootstrap with Some b -> Printf.sprintf ",\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
  let network_json = match network with Some n -> Printf.sprintf ",\"network\":\"%s\"" n | None -> "" in
  let json = "{" ^ name_json ^ ports_json ^ bootstrap_json ^ network_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/spawn" image_id) json in
  extract_json_value response "id"

(** Clone an image *)
let image_clone ?public_key ?secret_key image_id ?name ?description () =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"" (escape_json n) | None -> "" in
  let desc_json = match description with Some d -> Printf.sprintf "%s\"description\":\"%s\"" (if name_json <> "" then "," else "") (escape_json d) | None -> "" in
  let json = "{" ^ name_json ^ desc_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/clone" image_id) json in
  extract_json_value response "id"

(** Validate API keys *)
let validate_keys ?public_key ?secret_key () =
  api_post ?public_key ?secret_key "/keys/validate" "{}"

(* ============================================================================
   CLI - Legacy curl-based functions for CLI
   ============================================================================ *)

let curl_post api_key endpoint json =
  let (public_key, secret_key) = get_api_keys () in
  api_post ~public_key ~secret_key endpoint json

let curl_get api_key endpoint =
  let (public_key, secret_key) = get_api_keys () in
  api_get ~public_key ~secret_key endpoint

let curl_delete api_key endpoint =
  let (public_key, secret_key) = get_api_keys () in
  api_delete ~public_key ~secret_key endpoint

let curl_put_text endpoint body =
  let (public_key, secret_key) = get_api_keys () in
  let auth_headers = build_auth_headers public_key secret_key "PUT" endpoint body in
  let (code, _) = curl_request ~data:body
    (Printf.sprintf " -X PUT %s%s -H 'Content-Type: text/plain'%s" api_base endpoint auth_headers) in
  code >= 200 && code < 300

let max_env_content_size = 65536

let read_env_file path =
  if not (Sys.file_exists path) then begin
    Printf.fprintf stderr "%sError: Env file not found: %s%s\n" red path reset;
    exit 1
  end;
  read_file path

let build_env_content envs env_file =
  let lines = ref envs in
  (match env_file with
   | Some path ->
     let content = read_env_file path in
     let file_lines = String.split_on_char '\n' content in
     List.iter (fun line ->
       let trimmed = String.trim line in
       if String.length trimmed > 0 && trimmed.[0] <> '#' then
         lines := trimmed :: !lines
     ) file_lines
   | None -> ());
  String.concat "\n" (List.rev !lines)

let service_env_status service_id =
  let api_key = get_api_key () in
  curl_get api_key (Printf.sprintf "/services/%s/env" service_id)

let service_env_set service_id env_content =
  if String.length env_content > max_env_content_size then begin
    Printf.fprintf stderr "%sError: Env content exceeds maximum size of 64KB%s\n" red reset;
    false
  end else
    curl_put_text (Printf.sprintf "/services/%s/env" service_id) env_content

let service_env_export service_id =
  let api_key = get_api_key () in
  let (public_key, secret_key) = get_api_keys () in
  let endpoint = Printf.sprintf "/services/%s/env/export" service_id in
  let auth_headers = build_auth_headers public_key secret_key "POST" endpoint "{}" in
  let (_, response) = curl_request ~data:"{}"
    (Printf.sprintf " -X POST %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
  response

let service_env_delete service_id =
  let api_key = get_api_key () in
  try
    let _ = curl_delete api_key (Printf.sprintf "/services/%s/env" service_id) in
    true
  with
  | Api_error _ as e -> raise e
  | _ -> false

let service_env_command action target envs env_file =
  match action with
  | "status" ->
    (match target with
     | Some sid ->
       let response = service_env_status sid in
       let has_vault = match extract_json_value response "has_vault" with
         | Some "true" -> true
         | _ -> false
       in
       if has_vault then begin
         Printf.printf "%sVault: configured%s\n" green reset;
         (match extract_json_value response "env_count" with
          | Some c -> Printf.printf "Variables: %s\n" c
          | None -> ());
         (match extract_json_value response "updated_at" with
          | Some u -> Printf.printf "Updated: %s\n" u
          | None -> ())
       end else
         Printf.printf "%sVault: not configured%s\n" yellow reset
     | None ->
       Printf.fprintf stderr "%sError: service env status requires service ID%s\n" red reset;
       exit 1)
  | "set" ->
    (match target with
     | Some sid ->
       if envs = [] && env_file = None then begin
         Printf.fprintf stderr "%sError: service env set requires -e or --env-file%s\n" red reset;
         exit 1
       end;
       let env_content = build_env_content envs env_file in
       if service_env_set sid env_content then
         Printf.printf "%sVault updated for service %s%s\n" green sid reset
       else begin
         Printf.fprintf stderr "%sError: Failed to update vault%s\n" red reset;
         exit 1
       end
     | None ->
       Printf.fprintf stderr "%sError: service env set requires service ID%s\n" red reset;
       exit 1)
  | "export" ->
    (match target with
     | Some sid ->
       let response = service_env_export sid in
       (match extract_json_value response "content" with
        | Some content -> Printf.printf "%s" (unescape_json content)
        | None -> ())
     | None ->
       Printf.fprintf stderr "%sError: service env export requires service ID%s\n" red reset;
       exit 1)
  | "delete" ->
    (match target with
     | Some sid ->
       if service_env_delete sid then
         Printf.printf "%sVault deleted for service %s%s\n" green sid reset
       else begin
         Printf.fprintf stderr "%sError: Failed to delete vault%s\n" red reset;
         exit 1
       end
     | None ->
       Printf.fprintf stderr "%sError: service env delete requires service ID%s\n" red reset;
       exit 1)
  | _ ->
    Printf.fprintf stderr "%sError: Unknown env action: %s%s\n" red action reset;
    Printf.fprintf stderr "Usage: un.ml service env <status|set|export|delete> <service_id>\n";
    exit 1

(* Open browser *)
let open_browser url =
  Printf.printf "%sOpening browser: %s%s\n" blue url reset;
  let _ = match Sys.os_type with
    | "Unix" | "Cygwin" ->
      (try Sys.command (Printf.sprintf "xdg-open '%s' 2>/dev/null" url)
       with _ ->
         try Sys.command (Printf.sprintf "open '%s' 2>/dev/null" url)
         with _ -> 1)
    | "Win32" ->
      Sys.command (Printf.sprintf "start '%s'" url)
    | _ -> 1
  in ()

(* Parse JSON response for stdout/stderr/exit_code *)
let extract_field field json =
  try
    let pattern = "\"" ^ field ^ "\":\"\\([^\"]*\\)\"" in
    let regex = Str.regexp pattern in
    let _ = Str.search_forward regex json 0 in
    Some (Str.matched_group 1 json)
  with Not_found ->
    try
      let pattern = "\"" ^ field ^ "\":\\([0-9]+\\)" in
      let regex = Str.regexp pattern in
      let _ = Str.search_forward regex json 0 in
      Some (Str.matched_group 1 json)
    with Not_found -> None

(* Execute command *)
let execute_command file env_vars artifacts out_dir network vcpu =
  let api_key = get_api_key () in
  let ext = get_extension file in
  let language = match ext_to_lang ext with
    | Some lang -> lang
    | None ->
      Printf.fprintf stderr "Error: Unknown extension: %s\n" ext;
      exit 1
  in
  let code = read_file file in
  let env_json = if env_vars = [] then ""
    else ",\"env\":{" ^ (String.concat "," (List.map (fun (k, v) ->
      Printf.sprintf "\"%s\":\"%s\"" k (escape_json v)) env_vars)) ^ "}"
  in
  let artifacts_json = if artifacts then ",\"return_artifacts\":true" else "" in
  let network_json = match network with Some n -> Printf.sprintf ",\"network\":\"%s\"" n | None -> "" in
  let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
  let json = Printf.sprintf "{\"language\":\"%s\",\"code\":\"%s\"%s%s%s%s%s}"
    language (escape_json code) env_json artifacts_json network_json vcpu_json (os_json !cli_os) in

  let (public_key, secret_key) = get_api_keys () in
  let auth_headers = build_auth_headers public_key secret_key "POST" "/execute" json in
  let (_, response) = curl_request ~data:json
    (Printf.sprintf " -X POST %s/execute -H 'Content-Type: application/json'%s" api_base auth_headers) in

  (* Parse response *)
  (match extract_field "stdout" response with
   | Some s -> Printf.printf "%s%s%s" blue (unescape_json s) reset
   | None -> ());
  (match extract_field "stderr" response with
   | Some s -> Printf.fprintf stderr "%s%s%s" red (unescape_json s) reset
   | None -> ());
  let exit_code = match extract_field "exit_code" response with
    | Some s -> int_of_string s
    | None -> 0
  in
  exit exit_code

(** POST /keys/validate, empty body, signed; returns (http_code, body).
    Headers travel in a 0600 temp file. *)
let key_validate_post public_key secret_key =
  let endpoint = "/keys/validate" in
  let timestamp = string_of_int (int_of_float (Unix.time ())) in
  let signature = make_signature secret_key timestamp "POST" endpoint "" in
  let headers =
    Printf.sprintf "Authorization: Bearer %s\nX-Timestamp: %s\nX-Signature: %s\nContent-Type: application/json\n"
      public_key timestamp signature in
  let hdr_file = Filename.temp_file "un_ocaml_hdr" ".txt" in
  let oc = open_out_gen [Open_wronly; Open_creat; Open_trunc; Open_binary] 0o600 hdr_file in
  Unix.chmod hdr_file 0o600;
  output_string oc headers;
  close_out oc;
  let resp_hdr_file = write_private_temp "un_ocaml_resp" ".hdr" "" in
  let cmd = Printf.sprintf "curl -s --connect-timeout 30 --max-time 120 -D %s -w '\\n%%{http_code}' -X POST '%s%s' -H @%s"
      (Filename.quote resp_hdr_file) api_base endpoint (Filename.quote hdr_file) in
  let ic = Unix.open_process_in cmd in
  let rec read_all acc =
    try let line = input_line ic in read_all (line :: acc)
    with End_of_file -> acc
  in
  let rev_lines = read_all [] in
  let _ = Unix.close_process_in ic in
  (try Sys.remove hdr_file with _ -> ());
  let resp_headers = try read_file resp_hdr_file with _ -> "" in
  (try Sys.remove resp_hdr_file with _ -> ());
  let (code, resp_body) = match rev_lines with
    | code :: rest ->
      ((try int_of_string (String.trim code) with Failure _ -> 0), String.concat "\n" (List.rev rest))
    | [] -> (0, "") in
  check_http_limits code resp_body resp_headers;
  (code, resp_body)

(* Display key info (CLI_SPEC.md "un key output") *)
let display_key_result code response public_key =
  let state, reason =
    match code with
    | 200 ->
      let st = match extract_json_value response "status" with
        | Some s -> s
        | None ->
          (try ignore (Str.search_forward (Str.regexp "\"valid\"[ \t]*:[ \t]*true") response 0); "active"
           with Not_found -> "invalid") in
      (st, "status " ^ st)
    | 401 ->
      let err = match extract_json_value response "error" with Some e -> e | None -> "unauthorized" in
      let st = match err with
        | ":expired" | "expired" -> "expired"
        | ":suspended" | "suspended" -> "suspended"
        | _ -> "invalid" in
      (st, err)
    | 0 ->
      Printf.eprintf "%sError: request to %s/keys/validate failed%s\n" red api_base reset;
      exit 1
    | _ ->
      let msg = match extract_json_value response "error" with
        | Some e -> e
        | None -> (match extract_json_value response "message" with Some m -> m | None -> "") in
      Printf.eprintf "%sError: HTTP %d %s%s\n" red code msg reset;
      exit 4
  in
  match state with
  | "active" ->
    (* Billing (ticket #155): "billing" wins; else derive from deprecated "tier"
       (-1 free, 0 demo, other credit). Tier itself is never printed. *)
    let billing =
      match extract_json_value response "billing" with
      | Some b when b <> "" -> b
      | _ ->
        let re = Str.regexp "\"tier\"[ \t\r\n]*:[ \t\r\n]*\\(-?[0-9]+\\)" in
        (try
           ignore (Str.search_forward re response 0);
           (match int_of_string (Str.matched_group 1 response) with
            | -1 -> "free"
            | 0 -> "demo"
            | _ -> "credit")
         with Not_found | Failure _ -> "N/A")
    in
    let concurrency = match extract_json_int response "concurrency" with Some c -> string_of_int c | None -> "N/A" in
    let credit_usd = if billing = "credit" then extract_json_value response "credit_balance_usd" else None in
    let status = match extract_json_value response "status" with Some s -> s | None -> "N/A" in
    let expires, remaining =
      match extract_json_int response "valid_through" with
      | None -> ("N/A", "N/A")
      | Some vt ->
        let secs = vt / 1000 in
        let tm = Unix.gmtime (float_of_int secs) in
        let exp = Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02dZ"
            (tm.Unix.tm_year + 1900) (tm.Unix.tm_mon + 1) tm.Unix.tm_mday
            tm.Unix.tm_hour tm.Unix.tm_min tm.Unix.tm_sec in
        let left = secs - int_of_float (Unix.time ()) in
        let rem = if left <= 0 then "expired"
          else Printf.sprintf "%dd %dh %dm" (left / 86400) (left mod 86400 / 3600) (left mod 3600 / 60) in
        (exp, rem)
    in
    Printf.printf "%sValid%s\n" green reset;
    Printf.printf "Public Key: %s\n" public_key;
    Printf.printf "Billing: %s\n" billing;
    Printf.printf "Concurrency: %s\n" concurrency;
    (match credit_usd with Some c -> Printf.printf "Credit: $%s\n" c | None -> ());
    Printf.printf "Status: %s\n" status;
    Printf.printf "Expires: %s\n" expires;
    Printf.printf "Time Remaining: %s\n" remaining
  | "expired" ->
    Printf.printf "%sExpired%s\n" red reset;
    Printf.printf "Public Key: %s\n" public_key;
    Printf.printf "%sTo buy credit: Visit %s/buy-credit?key=%s%s\n" yellow portal_base public_key reset;
    exit 3
  | "suspended" ->
    Printf.printf "%sSuspended%s\n" red reset;
    Printf.printf "Public Key: %s\n" public_key;
    exit 3
  | _ ->
    Printf.printf "%sInvalid%s\n" red reset;
    Printf.printf "Public Key: %s\n" public_key;
    Printf.printf "Reason: %s\n" reason;
    exit 3

(* Key command; buy_credit = --buy-credit (buy credit page) *)
let key_command buy_credit =
  let (public_key, secret_key) = get_api_keys () in
  if buy_credit then begin
    let url = Printf.sprintf "%s/buy-credit?key=%s" portal_base public_key in
    Printf.printf "Opening buy credit page in browser...\n";
    Printf.printf "If browser doesn't open, visit: %s\n%!" url;
    open_browser url
  end else begin
    let code, response = key_validate_post public_key secret_key in
    display_key_result code response public_key
  end

(* ============================================================================
   Key rotation: un key --rotate [--otp CODE]  (see CLI_SPEC.md)
   ============================================================================ *)

(** The accounts.csv our credentials came from, or None (flags / env vars).
    Mirrors get_credentials' tiers. *)
let credentials_csv_path () =
  let env_set name = try ignore (Sys.getenv name); true with Not_found -> false in
  if !cli_account_index < 0 && env_set "UNSANDBOX_PUBLIC_KEY" && env_set "UNSANDBOX_SECRET_KEY" then None
  else begin
    let index =
      if !cli_account_index >= 0 then !cli_account_index
      else (try int_of_string (String.trim (Sys.getenv "UNSANDBOX_ACCOUNT"))
            with Not_found | Failure _ -> 0) in
    let home = try Sys.getenv "HOME" with Not_found -> "." in
    let home_csv = Filename.concat home ".unsandbox/accounts.csv" in
    List.find_opt (fun p -> load_csv_at p index <> None) [home_csv; "accounts.csv"]
  end

(** Write content to path with mode 0600 *)
let write_private_file path content =
  let oc = open_out_gen [Open_wronly; Open_creat; Open_trunc; Open_binary] 0o600 path in
  output_string oc content;
  close_out oc;
  Unix.chmod path 0o600

(** Replace the secret on the line whose first field equals public_key. Every
    other line, field, comment and our order stay as they are. Temp file (0600)
    in the same directory + rename. *)
let rewrite_accounts_csv path public_key new_secret =
  let lines = String.split_on_char '\n' (read_file path) in
  let changed = ref false in
  let lines = List.map (fun line ->
    let stripped = String.trim line in
    if !changed || stripped = "" || stripped.[0] = '#' then line
    else match String.split_on_char ',' line with
      | pk :: _ :: rest when String.trim pk = public_key ->
        changed := true;
        String.concat "," (pk :: new_secret :: rest)
      | _ -> line
  ) lines in
  if not !changed then false
  else begin
    let tmp = Filename.concat (Filename.dirname path)
        (Printf.sprintf ".%s.%d.tmp" (Filename.basename path) (Unix.getpid ())) in
    write_private_file tmp (String.concat "\n" lines);
    Unix.rename tmp path;
    true
  end

(** POST /keys/self/rotate-secret; returns (http_code, body, response headers). Headers travel in
    a 0600 temp file so our OTP never lands on a command line. *)
let rotate_post public_key secret_key sudo =
  let endpoint = "/keys/self/rotate-secret" in
  let body = "{}" in
  let timestamp = string_of_int (int_of_float (Unix.time ())) in
  let signature = make_signature secret_key timestamp "POST" endpoint body in
  let headers =
    Printf.sprintf "Authorization: Bearer %s\nX-Timestamp: %s\nX-Signature: %s\nContent-Type: application/json\n"
      public_key timestamp signature
    ^ (match sudo with
       | Some (otp, challenge) -> Printf.sprintf "X-Sudo-OTP: %s\nX-Sudo-Challenge: %s\n" otp challenge
       | None -> "") in
  let hdr_file = Filename.temp_file "un_ocaml_hdr" ".txt" in
  let body_file = Filename.temp_file "un_ocaml_body" ".json" in
  write_private_file hdr_file headers;
  write_private_file body_file body;
  let resp_hdr_file = write_private_temp "un_ocaml_resp" ".hdr" "" in
  let cmd = Printf.sprintf "curl -s --connect-timeout 30 --max-time 120 -D %s -w '\\n%%{http_code}' -X POST '%s%s' -H @%s --data-binary @%s"
      (Filename.quote resp_hdr_file) api_base endpoint (Filename.quote hdr_file) (Filename.quote body_file) in
  let ic = Unix.open_process_in cmd in
  let rec read_all acc =
    try let line = input_line ic in read_all (line :: acc)
    with End_of_file -> acc
  in
  let rev_lines = read_all [] in
  let _ = Unix.close_process_in ic in
  (try Sys.remove hdr_file with _ -> ());
  (try Sys.remove body_file with _ -> ());
  let resp_headers = try read_file resp_hdr_file with _ -> "" in
  (try Sys.remove resp_hdr_file with _ -> ());
  let (code, resp_body) = match rev_lines with
    | code :: rest ->
      ((try int_of_string (String.trim code) with Failure _ -> 0), String.concat "\n" (List.rev rest))
    | [] -> (0, "") in
  (* 402 / credit-403 / 429 are reported by key_rotate_command, after our
     challenge file has been handled *)
  (code, resp_body, resp_headers)

let key_rotate_command otp =
  let (public_key, secret_key) = get_api_keys () in
  let home = try Sys.getenv "HOME" with Not_found -> "." in
  let unsandbox_dir = Filename.concat home ".unsandbox" in
  let pk_hash =
    let ic = Unix.open_process_in
        (Printf.sprintf "printf %%s %s | sha256sum" (Filename.quote public_key)) in
    let line = try input_line ic with End_of_file -> "" in
    let _ = Unix.close_process_in ic in
    String.sub (line ^ String.make 16 '0') 0 16 in
  let challenge_file = Filename.concat unsandbox_dir ("rotate-" ^ pk_hash ^ ".challenge") in
  let fail (code, body, headers) =
    (try check_http_limits code body headers
     with Api_error { status; message; url; retry_after } ->
       List.iter (fun l -> Printf.fprintf stderr "%s\n" l)
         (api_error_lines status message url retry_after);
       exit 4);
    let error = extract_json_value body "error" in
    if code = 403 && error = Some "email_required" then begin
      Printf.fprintf stderr "Error: this key has no email; add one or use POST /keys/recover\n";
      exit 3
    end;
    if code = 401 then begin
      Printf.fprintf stderr "Error: authentication failed\n";
      exit 3
    end;
    let msg = match extract_json_value body "message", error with
      | Some m, _ -> m
      | None, Some e -> e
      | None, None -> Printf.sprintf "HTTP %d" code in
    Printf.fprintf stderr "Error: %s\n" msg;
    exit 4
  in
  let result =
    match otp with
    | Some code ->
      let challenge =
        try String.trim (read_file challenge_file)
        with Sys_error _ ->
          Printf.fprintf stderr "Error: no rotation in progress; run: un key --rotate\n";
          exit 2 in
      let ((status, _, _) as r) = rotate_post public_key secret_key (Some (String.trim code, challenge)) in
      (* Spent on success, gone on 404/410; kept on 0/400/401/403/429/5xx so a
         mistyped code or a rate limit can be retried *)
      if (status >= 200 && status < 300) || status = 404 || status = 410 then
        (try Sys.remove challenge_file with Sys_error _ -> ());
      Some r
    | None ->
      let (code, body, _) as r = rotate_post public_key secret_key None in
      if code <> 428 then Some r
      else begin
        let challenge = match extract_json_value body "challenge_id" with Some c -> c | None -> "" in
        if Unix.isatty Unix.stdin then begin
          Printf.fprintf stderr "One-time code emailed to the key owner.\n";
          Printf.fprintf stderr "Code: %!";
          let entered = try String.trim (input_line stdin) with End_of_file -> "" in
          if entered = "" then begin
            Printf.fprintf stderr "Error: cancelled\n";
            exit 1
          end;
          Some (rotate_post public_key secret_key (Some (entered, challenge)))
        end else begin
          (try Unix.mkdir unsandbox_dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
          write_private_file challenge_file challenge;
          Printf.printf "One-time code emailed to the key owner. Finish with: un key --rotate --otp CODE\n";
          None
        end
      end
  in
  match result with
  | None -> ()
  | Some ((code, body, _) as r) ->
    if code <> 200 then fail r;
    (match extract_json_value body "secret" with
     | None | Some "" ->
       Printf.fprintf stderr "Error: API returned no secret\n";
       exit 4
     | Some new_secret ->
       let updated = match credentials_csv_path () with
         | Some path when rewrite_accounts_csv path public_key new_secret ->
           Printf.printf "Secret rotated. Updated %s (public key %s).\n" path public_key;
           true
         | _ -> false in
       if not updated then begin
         Printf.printf "New secret (shown once, store it now): %s\n" new_secret;
         Printf.printf "Warning: UNSANDBOX_SECRET_KEY / -k still hold the old, now invalid, secret.\n"
       end)

(* Session command *)
let session_command action shell network vcpu input_files =
  let api_key = get_api_key () in
  match action with
  | "list" ->
    let response = curl_get api_key "/sessions" in
    Printf.printf "%s\n" response
  | "kill" ->
    (match shell with
     | Some sid ->
       let _ = curl_delete api_key ("/sessions/" ^ sid) in
       Printf.printf "%sSession terminated: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --kill requires session ID\n";
       exit 1)
  | "create" ->
    let sh = match shell with Some s -> s | None -> "bash" in
    let network_json = match network with Some n -> Printf.sprintf ",\"network\":\"%s\"" n | None -> "" in
    let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
    let input_files_json = build_input_files_json input_files in
    let json = Printf.sprintf "{\"shell\":\"%s\"%s%s%s%s}" sh network_json vcpu_json input_files_json (os_json !cli_os) in
    let response = curl_post api_key "/sessions" json in
    Printf.printf "%sSession created (WebSocket required)%s\n" yellow reset;
    Printf.printf "%s\n" response
  | _ -> ()

(* Set unfreeze_on_demand for a service *)
let set_service_unfreeze_on_demand service_id enabled =
  let (public_key, secret_key) = get_api_keys () in
  let enabled_str = if enabled then "true" else "false" in
  let json = Printf.sprintf "{\"unfreeze_on_demand\":%s}" enabled_str in
  let endpoint = Printf.sprintf "/services/%s" service_id in
  let auth_headers = build_auth_headers public_key secret_key "PATCH" endpoint json in
  let (_, body) = curl_request ~data:json
    (Printf.sprintf " -X PATCH %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
  print_string body;
  true

(* Service command *)
let service_command action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand input_files envs env_file =
  let api_key = get_api_key () in
  match action with
  | "env" ->
    service_env_command (match name with Some n -> n | None -> "") (match ports with Some p -> Some p | None -> None) envs env_file
  | "env_cmd" ->
    (match (name, ports) with
     | (Some act, target) -> service_env_command act target envs env_file
     | _ ->
       Printf.fprintf stderr "Error: service env requires action\n";
       exit 1)
  | "list" ->
    let response = curl_get api_key "/services" in
    Printf.printf "%s\n" response
  | "info" ->
    (match name with
     | Some sid ->
       let response = curl_get api_key ("/services/" ^ sid) in
       Printf.printf "%s\n" response
     | None ->
       Printf.fprintf stderr "Error: --info requires service ID\n";
       exit 1)
  | "logs" ->
    (match name with
     | Some sid ->
       let response = curl_get api_key ("/services/" ^ sid ^ "/logs") in
       Printf.printf "%s\n" response
     | None ->
       Printf.fprintf stderr "Error: --logs requires service ID\n";
       exit 1)
  | "sleep" ->
    (match name with
     | Some sid ->
       let _ = curl_post api_key ("/services/" ^ sid ^ "/freeze") "{}" in
       Printf.printf "%sService frozen: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --freeze requires service ID\n";
       exit 1)
  | "wake" ->
    (match name with
     | Some sid ->
       let _ = curl_post api_key ("/services/" ^ sid ^ "/unfreeze") "{}" in
       Printf.printf "%sService unfreezing: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --unfreeze requires service ID\n";
       exit 1)
  | "destroy" ->
    (match name with
     | Some sid ->
       (match api_delete_with_sudo ("/services/" ^ sid) with
        | SudoSuccess _ -> Printf.printf "%sService destroyed: %s%s\n" green sid reset
        | SudoCancelled -> exit 1
        | SudoError msg ->
          Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
          exit 1)
     | None ->
       Printf.fprintf stderr "Error: --destroy requires service ID\n";
       exit 1)
  | "resize" ->
    (match (name, vcpu) with
     | (Some sid, Some v) ->
       if v < 1 || v > 8 then begin
         Printf.fprintf stderr "%sError: vCPU must be between 1 and 8%s\n" red reset;
         exit 1
       end;
       let json = Printf.sprintf "{\"vcpu\":%d}" v in
       let endpoint = Printf.sprintf "/services/%s" sid in
       let (public_key, secret_key) = get_api_keys () in
       let auth_headers = build_auth_headers public_key secret_key "PATCH" endpoint json in
       let (_, body) = curl_request ~data:json
         (Printf.sprintf " -X PATCH %s%s -H 'Content-Type: application/json'%s" api_base endpoint auth_headers) in
       print_string body;
       let ram = v * 2 in
       Printf.printf "%sService resized to %d vCPU, %d GB RAM%s\n" green v ram reset
     | (Some _, None) ->
       Printf.fprintf stderr "%sError: --resize requires --vcpu or -v%s\n" red reset;
       exit 1
     | (None, _) ->
       Printf.fprintf stderr "Error: --resize requires service ID\n";
       exit 1)
  | "set_unfreeze_on_demand" ->
    (match (name, ports) with
     | (Some sid, Some enabled_str) ->
       let enabled = enabled_str = "true" || enabled_str = "1" in
       let _ = set_service_unfreeze_on_demand sid enabled in
       let status = if enabled then "enabled" else "disabled" in
       Printf.printf "%sUnfreeze-on-demand %s for service: %s%s\n" green status sid reset
     | _ ->
       Printf.fprintf stderr "Error: --set-unfreeze-on-demand requires service ID and enabled (true/false)\n";
       exit 1)
  | "execute" ->
    (match name with
     | Some sid ->
       (match bootstrap with
        | Some cmd ->
          let json = Printf.sprintf "{\"command\":\"%s\"}" (escape_json cmd) in
          let response = curl_post api_key ("/services/" ^ sid ^ "/execute") json in
          (match extract_field "stdout" response with
           | Some s -> Printf.printf "%s%s%s" blue (unescape_json s) reset
           | None -> ())
        | None ->
          Printf.fprintf stderr "Error: --command required with --execute\n";
          exit 1)
     | None ->
       Printf.fprintf stderr "Error: --execute requires service ID\n";
       exit 1)
  | "dump_bootstrap" ->
    (match name with
     | Some sid ->
       Printf.fprintf stderr "Fetching bootstrap script from %s...\n" sid;
       let json = "{\"command\":\"cat /tmp/bootstrap.sh\"}" in
       let response = curl_post api_key ("/services/" ^ sid ^ "/execute") json in
       (match extract_field "stdout" response with
        | Some s ->
          let script = unescape_json s in
          (match service_type with
           | Some file ->
             let oc = open_out file in
             output_string oc script;
             close_out oc;
             Unix.chmod file 0o755;
             Printf.printf "Bootstrap saved to %s\n" file
           | None ->
             Printf.printf "%s" script)
        | None ->
          Printf.fprintf stderr "%sError: Failed to fetch bootstrap (service not running or no bootstrap file)%s\n" red reset;
          exit 1)
     | None ->
       Printf.fprintf stderr "Error: --dump-bootstrap requires service ID\n";
       exit 1)
  | "create" ->
    (match name with
     | Some n ->
       let ports_json = match ports with Some p -> Printf.sprintf ",\"ports\":[%s]" p | None -> "" in
       let bootstrap_json = match bootstrap with Some b -> Printf.sprintf ",\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
       let bootstrap_content_json = match bootstrap_file with
         | Some f ->
           let content = read_file f in
           Printf.sprintf ",\"bootstrap_content\":\"%s\"" (escape_json content)
         | None -> ""
       in
       let service_type_json = match service_type with Some t -> Printf.sprintf ",\"service_type\":\"%s\"" t | None -> "" in
       let network_json = match network with Some net -> Printf.sprintf ",\"network\":\"%s\"" net | None -> "" in
       let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
       let unfreeze_on_demand_json = if unfreeze_on_demand then ",\"unfreeze_on_demand\":true" else "" in
       let input_files_json = build_input_files_json input_files in
       let json = Printf.sprintf "{\"name\":\"%s\"%s%s%s%s%s%s%s%s%s}" n ports_json bootstrap_json bootstrap_content_json service_type_json network_json vcpu_json unfreeze_on_demand_json input_files_json (os_json !cli_os) in
       let response = curl_post api_key "/services" json in
       Printf.printf "%sService created%s\n" green reset;
       Printf.printf "%s\n" response;
       (* Auto-set vault if env vars were provided *)
       (match extract_json_value response "id" with
        | Some service_id when envs <> [] || env_file <> None ->
          let env_content = build_env_content envs env_file in
          if String.length env_content > 0 then
            if service_env_set service_id env_content then
              Printf.printf "%sVault configured with environment variables%s\n" green reset
            else
              Printf.printf "%sWarning: Failed to set vault%s\n" yellow reset
        | _ -> ())
     | None ->
       Printf.fprintf stderr "Error: --name required to create service\n";
       exit 1)
  | _ -> ()

(* Parse -f flags from argument list *)
let rec parse_input_files acc = function
  | [] -> List.rev acc
  | "-f" :: file :: rest ->
    if Sys.file_exists file then
      parse_input_files (file :: acc) rest
    else begin
      Printf.fprintf stderr "Error: File not found: %s\n" file;
      exit 1
    end
  | _ :: rest -> parse_input_files acc rest

(* ============================================================================
   CLI Entry Point
   ============================================================================ *)

(* Languages command *)
let languages_command json_output =
  let response = languages () in
  if json_output then begin
    (* Extract languages array and output as JSON *)
    let pattern = "\"languages\":\\s*\\[\\([^]]*\\)\\]" in
    let regex = Str.regexp pattern in
    try
      let _ = Str.search_forward regex response 0 in
      let langs_str = Str.matched_group 1 response in
      Printf.printf "[%s]\n" langs_str
    with Not_found ->
      Printf.printf "[]\n"
  end else begin
    (* Extract each language and print one per line *)
    let pattern = "\"\\([a-zA-Z0-9_+-]+\\)\"" in
    let regex = Str.regexp pattern in
    (* Find the languages array first *)
    let langs_pattern = "\"languages\":\\s*\\[\\([^]]*\\)\\]" in
    let langs_regex = Str.regexp langs_pattern in
    try
      let _ = Str.search_forward langs_regex response 0 in
      let langs_str = Str.matched_group 1 response in
      let rec extract_langs pos =
        try
          let _ = Str.search_forward regex langs_str pos in
          let lang = Str.matched_group 1 langs_str in
          Printf.printf "%s\n" lang;
          extract_langs (Str.match_end ())
        with Not_found -> ()
      in
      extract_langs 0
    with Not_found -> ()
  end

(* Image command *)
let image_command args =
  let api_key = get_api_key () in
  let rec parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports = function
    | [] ->
      if list_mode then begin
        let response = curl_get api_key "/images" in
        Printf.printf "%s\n" response
      end
      else if info_id <> "" then begin
        let response = curl_get api_key (Printf.sprintf "/images/%s" info_id) in
        Printf.printf "%s\n" response
      end
      else if delete_id <> "" then begin
        (match api_delete_with_sudo (Printf.sprintf "/images/%s" delete_id) with
         | SudoSuccess _ -> Printf.printf "%sImage deleted: %s%s\n" green delete_id reset
         | SudoCancelled -> exit 1
         | SudoError msg ->
           Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
           exit 1)
      end
      else if lock_id <> "" then begin
        let _ = curl_post api_key (Printf.sprintf "/images/%s/lock" lock_id) "{}" in
        Printf.printf "%sImage locked: %s%s\n" green lock_id reset
      end
      else if unlock_id <> "" then begin
        (match api_post_with_sudo (Printf.sprintf "/images/%s/unlock" unlock_id) "{}" with
         | SudoSuccess _ -> Printf.printf "%sImage unlocked: %s%s\n" green unlock_id reset
         | SudoCancelled -> exit 1
         | SudoError msg ->
           Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
           exit 1)
      end
      else if publish_id <> "" then begin
        if source_type = "" then begin
          Printf.fprintf stderr "%sError: --publish requires --source-type (service or snapshot)%s\n" red reset;
          exit 1
        end;
        let name_json = if name <> "" then Printf.sprintf ",\"name\":\"%s\"" name else "" in
        let json = Printf.sprintf "{\"source_type\":\"%s\",\"source_id\":\"%s\"%s}" source_type publish_id name_json in
        let response = curl_post api_key "/images/publish" json in
        Printf.printf "%sImage published%s\n" green reset;
        Printf.printf "%s\n" response
      end
      else if visibility_id <> "" && visibility_mode <> "" then begin
        let json = Printf.sprintf "{\"visibility\":\"%s\"}" visibility_mode in
        let _ = curl_post api_key (Printf.sprintf "/images/%s/visibility" visibility_id) json in
        Printf.printf "%sImage visibility set to %s: %s%s\n" green visibility_mode visibility_id reset
      end
      else if spawn_id <> "" then begin
        let name_json = if name <> "" then Printf.sprintf "\"name\":\"%s\"" name else "" in
        let ports_json = if ports <> "" then Printf.sprintf "%s\"ports\":[%s]" (if name <> "" then "," else "") ports else "" in
        let json = Printf.sprintf "{%s%s}" name_json ports_json in
        let response = curl_post api_key (Printf.sprintf "/images/%s/spawn" spawn_id) json in
        Printf.printf "%sService spawned from image%s\n" green reset;
        Printf.printf "%s\n" response
      end
      else if clone_id <> "" then begin
        let name_json = if name <> "" then Printf.sprintf "{\"name\":\"%s\"}" name else "{}" in
        let response = curl_post api_key (Printf.sprintf "/images/%s/clone" clone_id) name_json in
        Printf.printf "%sImage cloned%s\n" green reset;
        Printf.printf "%s\n" response
      end
      else begin
        Printf.fprintf stderr "%sError: Use --list, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, or --clone%s\n" red reset;
        exit 1
      end
    | "--list" :: rest -> parse_args true info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "-l" :: rest -> parse_args true info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--info" :: id :: rest -> parse_args list_mode id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--delete" :: id :: rest -> parse_args list_mode info_id id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--lock" :: id :: rest -> parse_args list_mode info_id delete_id id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--unlock" :: id :: rest -> parse_args list_mode info_id delete_id lock_id id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--publish" :: id :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--source-type" :: t :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id t visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--visibility" :: id :: mode :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type id mode spawn_id clone_id name ports rest
    | "--spawn" :: id :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode id clone_id name ports rest
    | "--clone" :: id :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id id name ports rest
    | "--name" :: n :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id n ports rest
    | "--ports" :: p :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name p rest
    | _ :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
  in
  parse_args false "" "" "" "" "" "" "" "" "" "" "" "" args

let strip_account_arg args =
  let rec aux = function
    | [] -> []
    | "--account" :: n_str :: rest ->
      (try cli_account_index := int_of_string (String.trim n_str)
       with Failure _ ->
         Printf.fprintf stderr "Error: --account requires an integer argument\n";
         exit 1);
      aux rest
    | arg :: rest -> arg :: aux rest
  in
  aux args

(* Strip global --os OS / --os=OS (before our subcommand or source file),
   validate it and set cli_os. Exits before any request. *)
let strip_os_arg args =
  let set_os value =
    match normalize_os value with
    | Ok v -> cli_os := Some v
    | Error _ ->
      Printf.fprintf stderr "Error: invalid --os '%s' (expected linux or freebsd)\n" value;
      exit 1
  in
  let rec aux = function
    | [] -> []
    | ["--os"] ->
      Printf.fprintf stderr "Error: --os requires a value: linux or freebsd\n";
      exit 1
    | "--os" :: value :: rest -> set_os value; aux rest
    | arg :: rest when String.length arg >= 5 && String.sub arg 0 5 = "--os=" ->
      set_os (String.sub arg 5 (String.length arg - 5)); aux rest
    | ("session" | "service" | "key" | "image" | "languages") as sub :: rest -> sub :: rest
    | arg :: rest -> arg :: aux rest
  in
  aux args

let main () =
  Random.self_init ();
  let raw_args = Array.to_list Sys.argv in
  let args = strip_account_arg (strip_os_arg (List.tl raw_args)) in
  match args with
  | [] ->
    Printf.printf "Usage: un.ml [--account N] [options] <source_file>\n";
    Printf.printf "       un.ml [--account N] session [options]\n";
    Printf.printf "       un.ml [--account N] service [options]\n";
    Printf.printf "       un.ml [--account N] image [options]\n";
    Printf.printf "       un.ml [--account N] service env <action> <service_id>\n";
    Printf.printf "       un.ml languages [--json]\n";
    Printf.printf "       un.ml key [--buy-credit]      (buy credit)\n";
    Printf.printf "       un.ml key --rotate [--otp CODE]\n\n";
    Printf.printf "Global options:\n";
    Printf.printf "  --account N    Use accounts.csv row N (bypasses env vars)\n";
    Printf.printf "  --os OS        Target OS: linux (default) or freebsd (execute, session, service)\n\n";
    Printf.printf "Service options: --name, --ports, --bootstrap, --bootstrap-file, -e KEY=VALUE, --env-file FILE\n";
    Printf.printf "Service env commands: status, set, export, delete\n";
    Printf.printf "Image options: --list, --info ID, --delete ID, --lock ID, --unlock ID,\n";
    Printf.printf "               --publish ID --source-type TYPE, --visibility ID MODE,\n";
    Printf.printf "               --spawn ID, --clone ID, --name NAME, --ports PORTS\n";
    Printf.printf "Languages options: --json (output as JSON array)\n";
    exit 1
  | "languages" :: rest ->
    let json_output = List.mem "--json" rest in
    languages_command json_output
  | "image" :: rest ->
    image_command rest
  | "key" :: rest ->
    let buy_credit = List.mem "--buy-credit" rest in
    let rec find_otp = function
      | "--otp" :: code :: _ -> Some code
      | _ :: rest -> find_otp rest
      | [] -> None
    in
    if List.mem "--rotate" rest then key_rotate_command (find_otp rest)
    else key_command buy_credit
  | "session" :: rest ->
    let input_files = parse_input_files [] rest in
    let rec parse_session action shell network vcpu = function
      | [] -> session_command action shell network vcpu input_files
      | "--list" :: rest -> parse_session "list" shell network vcpu rest
      | "--kill" :: id :: rest -> parse_session "kill" (Some id) network vcpu rest
      | "--shell" :: sh :: rest | "-s" :: sh :: rest -> parse_session action (Some sh) network vcpu rest
      | "-n" :: net :: rest -> parse_session action shell (Some net) vcpu rest
      | "-v" :: v :: rest -> parse_session action shell network (Some (int_of_string v)) rest
      | "-f" :: _ :: rest -> parse_session action shell network vcpu rest (* skip -f, already parsed *)
      | arg :: rest ->
        if String.length arg > 0 && arg.[0] = '-' then begin
          Printf.fprintf stderr "Unknown option: %s\n" arg;
          Printf.fprintf stderr "Usage: un.ml session [options]\n";
          exit 1
        end else
          parse_session action shell network vcpu rest
    in
    parse_session "create" None None None rest
  | "service" :: rest ->
    let input_files = parse_input_files [] rest in
    let rec parse_envs acc = function
      | [] -> List.rev acc
      | "-e" :: kv :: rest -> parse_envs (kv :: acc) rest
      | _ :: rest -> parse_envs acc rest
    in
    let envs = parse_envs [] rest in
    let rec parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file = function
      | [] -> service_command action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand input_files envs env_file
      | "env" :: env_action :: target :: rest when not (String.length target > 0 && target.[0] = '-') ->
        parse_service "env_cmd" (Some env_action) (Some target) bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "env" :: env_action :: rest ->
        parse_service "env_cmd" (Some env_action) None bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--list" :: rest -> parse_service "list" name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--info" :: id :: rest -> parse_service "info" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--logs" :: id :: rest -> parse_service "logs" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--freeze" :: id :: rest -> parse_service "sleep" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--unfreeze" :: id :: rest -> parse_service "wake" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--destroy" :: id :: rest -> parse_service "destroy" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--resize" :: id :: rest -> parse_service "resize" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--vcpu" :: v :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network (Some (int_of_string v)) unfreeze_on_demand env_file rest
      | "--execute" :: id :: "--command" :: cmd :: rest -> parse_service "execute" (Some id) ports (Some cmd) bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--dump-bootstrap" :: id :: file :: rest -> parse_service "dump_bootstrap" (Some id) ports bootstrap (Some file) service_type network vcpu unfreeze_on_demand env_file rest
      | "--dump-bootstrap" :: id :: rest -> parse_service "dump_bootstrap" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--name" :: n :: rest -> parse_service "create" (Some n) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--ports" :: p :: rest -> parse_service action name (Some p) bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--bootstrap" :: b :: rest -> parse_service action name ports (Some b) bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--bootstrap-file" :: f :: rest -> parse_service action name ports bootstrap (Some f) service_type network vcpu unfreeze_on_demand env_file rest
      | "--type" :: t :: rest -> parse_service action name ports bootstrap bootstrap_file (Some t) network vcpu unfreeze_on_demand env_file rest
      | "-n" :: net :: rest -> parse_service action name ports bootstrap bootstrap_file service_type (Some net) vcpu unfreeze_on_demand env_file rest
      | "-v" :: v :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network (Some (int_of_string v)) unfreeze_on_demand env_file rest
      | "--env-file" :: f :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand (Some f) rest
      | "--unfreeze-on-demand" :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu true env_file rest
      | "--set-unfreeze-on-demand" :: id :: enabled :: rest -> parse_service "set_unfreeze_on_demand" (Some id) (Some enabled) bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "-e" :: _ :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest (* skip -e, already parsed *)
      | "-f" :: _ :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest (* skip -f, already parsed *)
      | _ :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
    in
    parse_service "create" None None None None None None None false None rest
  | args ->
    let rec parse_execute file env_vars artifacts out_dir network vcpu = function
      | [] -> execute_command file env_vars artifacts out_dir network vcpu
      | "-e" :: kv :: rest ->
        (try
          let eq_pos = String.index kv '=' in
          let k = String.sub kv 0 eq_pos in
          let v = String.sub kv (eq_pos + 1) (String.length kv - eq_pos - 1) in
          parse_execute file ((k, v) :: env_vars) artifacts out_dir network vcpu rest
        with Not_found -> parse_execute file env_vars artifacts out_dir network vcpu rest)
      | "-a" :: rest -> parse_execute file env_vars true out_dir network vcpu rest
      | "-o" :: dir :: rest -> parse_execute file env_vars artifacts (Some dir) network vcpu rest
      | "-n" :: net :: rest -> parse_execute file env_vars artifacts out_dir (Some net) vcpu rest
      | "-v" :: v :: rest -> parse_execute file env_vars artifacts out_dir network (Some (int_of_string v)) rest
      | arg :: rest ->
        if file = "" && not (String.get arg 0 = '-') then
          parse_execute arg env_vars artifacts out_dir network vcpu rest
        else
          parse_execute file env_vars artifacts out_dir network vcpu rest
    in
    parse_execute "" [] false None None None args

(* CLI entry: 402 / 429 print a clean message (+ top-up link / retry hint) *)
let () =
  try main () with
  | Api_error { status; message; url; retry_after } ->
    List.iter (fun l -> Printf.fprintf stderr "%s%s%s\n" red l reset)
      (api_error_lines status message url retry_after);
    exit 1
