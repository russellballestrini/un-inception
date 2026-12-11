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
  input_files: string list;          (** Input file paths (basename) *)
  input_file_paths: string list;     (** Input file paths (preserve relative path) *)
  network_mode: string;              (** "zerotrust" or "semitrusted" *)
  ttl: int;                          (** Execution timeout in seconds *)
  vcpu: int;                         (** vCPU count (1-8) *)
  return_artifacts: bool;            (** Return compiled artifacts *)
}

(** Default execution options *)
let default_exec_options = {
  env = [];
  input_files = [];
  input_file_paths = [];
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
  status: string;  (** "pending", "running", "queued", "completed", "failed", "timeout", "cancelled" *)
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
  (* Portable: no GNU-only -w0; "--" stops option parsing; strip line breaks *)
  let cmd = Printf.sprintf "base64 -- %s | tr -d '\\r\\n'" (Filename.quote filename) in
  let ic = Unix.open_process_in cmd in
  let result = try input_line ic with End_of_file -> "" in
  let _ = Unix.close_process_in ic in
  String.trim result

(** Get file extension *)
let get_extension filename =
  try
    let dot_pos = String.rindex filename '.' in
    String.sub filename dot_pos (String.length filename - dot_pos)
  with Not_found -> ""

(** Language for a compound suffix (".deno.ts", ".dotnet.cs"), checked before
    our single extension. Needs a stem: "x.deno.ts" is deno, ".deno.ts" is not. *)
let compound_ext_lang filename =
  let base = Filename.basename filename in
  let bl = String.length base in
  let check (suffix, lang) =
    let sl = String.length suffix in
    if bl > sl && String.sub base (bl - sl) sl = suffix then Some lang else None in
  List.fold_left (fun acc pair -> match acc with Some _ -> acc | None -> check pair)
    None [(".deno.ts", "deno"); (".dotnet.cs", "dotnet")]

(** Language for a filename: compound suffix first, then our single extension *)
let file_to_lang filename =
  match compound_ext_lang filename with
  | Some lang -> Some lang
  | None -> ext_to_lang (get_extension filename)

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
    | '\b' -> Buffer.add_string buf "\\b"
    | '\012' -> Buffer.add_string buf "\\f"
    | c when Char.code c < 0x20 ->
      Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
    | _ -> Buffer.add_char buf c
  ) s;
  Buffer.contents buf

(** Build input_files JSON from list of (filepath, preserve_path) pairs *)
let build_input_files_json_specs files =
  if files = [] then ""
  else
    let entries = List.map (fun (f, preserve_path) ->
      let name = if preserve_path then f else Filename.basename f in
      let content = base64_encode_file f in
      Printf.sprintf "{\"filename\":\"%s\",\"content\":\"%s\"}" (escape_json name) content
    ) files in
    ",\"input_files\":[" ^ (String.concat "," entries) ^ "]"

(** Build input_files JSON from list of filenames *)
let build_input_files_json ?(preserve_path=false) files =
  build_input_files_json_specs (List.map (fun f -> (f, preserve_path)) files)

(** Percent-encode a string for use in a URL path segment or query value
    (RFC 3986 unreserved characters pass through unchanged) *)
let percent_encode s =
  let buf = Buffer.create (String.length s * 3) in
  String.iter (fun c ->
    match c with
    | 'A'..'Z' | 'a'..'z' | '0'..'9' | '-' | '_' | '.' | '~' -> Buffer.add_char buf c
    | _ -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c))
  ) s;
  Buffer.contents buf

(** Unescape a JSON string body in one pass: backslash, quote, slash, n, r, t, b, f and
    uXXXX (surrogate pairs combined) to UTF-8; a malformed uXXXX stays literal. *)
let unescape_json s =
  let n = String.length s in
  let buf = Buffer.create n in
  let hex4 i =
    if i + 4 > n then None
    else begin
      let v = ref 0 and ok = ref true in
      for k = i to i + 3 do
        let d = match s.[k] with
          | '0' .. '9' as c -> Char.code c - 48
          | 'a' .. 'f' as c -> Char.code c - 87
          | 'A' .. 'F' as c -> Char.code c - 55
          | _ -> ok := false; 0 in
        v := !v * 16 + d
      done;
      if !ok then Some !v else None
    end in
  let add_cp cp =
    Buffer.add_utf_8_uchar buf (if Uchar.is_valid cp then Uchar.of_int cp else Uchar.rep) in
  let rec go i =
    if i >= n then ()
    else if s.[i] <> '\\' || i + 1 >= n then begin
      Buffer.add_char buf s.[i]; go (i + 1)
    end else
      match s.[i + 1] with
      | 'n' -> Buffer.add_char buf '\n'; go (i + 2)
      | 'r' -> Buffer.add_char buf '\r'; go (i + 2)
      | 't' -> Buffer.add_char buf '\t'; go (i + 2)
      | 'b' -> Buffer.add_char buf '\b'; go (i + 2)
      | 'f' -> Buffer.add_char buf '\012'; go (i + 2)
      | 'u' ->
        (match hex4 (i + 2) with
         | Some hi when hi >= 0xD800 && hi <= 0xDBFF
                        && i + 7 < n && s.[i + 6] = '\\' && s.[i + 7] = 'u' ->
           (match hex4 (i + 8) with
            | Some lo when lo >= 0xDC00 && lo <= 0xDFFF ->
              add_cp (0x10000 + ((hi - 0xD800) lsl 10) + (lo - 0xDC00)); go (i + 12)
            | _ -> add_cp hi; go (i + 6))
         | Some cp -> add_cp cp; go (i + 6)
         | None -> Buffer.add_string buf "\\u"; go (i + 2))
      | c -> Buffer.add_char buf c; go (i + 2)   (* backslash, quote, slash, and others *)
  in
  go 0;
  Buffer.contents buf

(** First index at or after [i] that is not JSON whitespace *)
let json_skip_ws s i =
  let n = String.length s in
  let j = ref i in
  while !j < n && (match s.[!j] with ' ' | '\t' | '\r' | '\n' -> true | _ -> false) do incr j done;
  !j

(** Index just past our closing quote of a JSON string opening at [i];
    escape-aware. Raises Not_found when unterminated. *)
let json_string_end s i =
  let n = String.length s in
  let rec go j =
    if j >= n then raise Not_found
    else match s.[j] with
      | '\\' -> go (j + 2)
      | '"' -> j + 1
      | _ -> go (j + 1) in
  go (i + 1)

(** Index just past our JSON value starting at [i] (string, object, array
    or literal). Raises Not_found when truncated. *)
let json_value_end s i =
  let n = String.length s in
  if i >= n then raise Not_found
  else match s.[i] with
    | '"' -> json_string_end s i
    | '{' | '[' ->
      let rec go j depth =
        if j >= n then raise Not_found
        else match s.[j] with
          | '"' -> go (json_string_end s j) depth
          | '{' | '[' -> go (j + 1) (depth + 1)
          | '}' | ']' -> if depth = 1 then j + 1 else go (j + 1) (depth - 1)
          | _ -> go (j + 1) depth in
      go i 0
    | _ ->
      let rec go j =
        if j >= n then j
        else match s.[j] with
          | ',' | '}' | ']' | ' ' | '\t' | '\r' | '\n' -> j
          | _ -> go (j + 1) in
      let j = go i in
      if j = i then raise Not_found else j

(** Raw (start, stop) span of top-level [key]'s value in a JSON object:
    None when our object lacks it; Not_found when our text is not an object. *)
let json_top_span s key =
  let n = String.length s in
  let rec members i =
    let i = json_skip_ws s i in
    if i >= n then raise Not_found
    else match s.[i] with
      | '}' -> None
      | ',' -> members (i + 1)
      | '"' ->
        let kend = json_string_end s i in
        let k = unescape_json (String.sub s (i + 1) (kend - i - 2)) in
        let c = json_skip_ws s kend in
        if c >= n || s.[c] <> ':' then raise Not_found;
        let v = json_skip_ws s (c + 1) in
        let vend = json_value_end s v in
        if k = key then Some (v, vend) else members vend
      | _ -> raise Not_found in
  let i = json_skip_ws s 0 in
  if i < n && s.[i] = '{' then members (i + 1) else raise Not_found

(** Fallback for partial / non-object text: first "key" <ws> : <ws> value *)
let json_scan_span s key =
  let pat = "\"" ^ key ^ "\"" in
  let re = Str.regexp_string pat in
  let n = String.length s in
  let rec from i =
    match (try Some (Str.search_forward re s i) with Not_found | Invalid_argument _ -> None) with
    | None -> None
    | Some p ->
      let after = p + String.length pat in
      let c = json_skip_ws s after in
      if c < n && s.[c] = ':' then begin
        let v = json_skip_ws s (c + 1) in
        match (try Some (v, json_value_end s v) with Not_found -> None) with
        | Some _ as r -> r
        | None -> from after
      end else from after in
  from 0

(** Top-level key first; otherwise (absent there, or text that is not a
    complete object) our first "key": value anywhere, as before. *)
let json_span s key =
  match (try json_top_span s key with Not_found -> None) with
  | Some _ as r -> r
  | None -> json_scan_span s key

(** Raw (still escaped) body of top-level string [key]; escaped quotes never
    truncate it. Pass through unescape_json to decode. *)
let extract_json_value json_str key =
  match json_span json_str key with
  | Some (a, b) when b - a >= 2 && json_str.[a] = '"' -> Some (String.sub json_str (a + 1) (b - a - 2))
  | _ -> None

(** Raw text of top-level object [key] *)
let extract_json_object json_str key =
  match json_span json_str key with
  | Some (a, b) when json_str.[a] = '{' -> Some (String.sub json_str a (b - a))
  | _ -> None

(** ID from a create response: our primary field (session_id, service_id,
    job_id), falling back to "id" *)
let extract_id response primary =
  match extract_json_value response primary with
  | Some id -> Some id
  | None -> extract_json_value response "id"

(** True when our JSON text has [key] as an object key *)
let has_json_key json_str key =
  try
    ignore (Str.search_forward (Str.regexp ("\"" ^ key ^ "\"[ \t\r\n]*:")) json_str 0);
    true
  with Not_found -> false

(** Extract JSON integer value (optional leading "-") *)
let extract_json_int json_str key =
  match json_span json_str key with
  | Some (a, b) ->
    let raw = String.sub json_str a (b - a) in
    let n = String.length raw in
    let j = ref (if n > 0 && raw.[0] = '-' then 1 else 0) in
    while !j < n && raw.[!j] >= '0' && raw.[!j] <= '9' do incr j done;
    int_of_string_opt (String.sub raw 0 !j)
  | None -> None

(** Job payloads may nest stdout/stderr/exit_code/artifacts under "result":
    look at our top level first, then inside a nested "result" object. *)
let extract_result_value json_str key =
  match extract_json_value json_str key with
  | Some _ as v -> v
  | None ->
    (match extract_json_object json_str "result" with
     | Some r -> extract_json_value r key
     | None -> None)

let extract_result_int json_str key =
  match extract_json_int json_str key with
  | Some _ as v -> v
  | None ->
    (match extract_json_object json_str "result" with
     | Some r -> extract_json_int r key
     | None -> None)

(** HOME, or None when it is unset or empty. Never falls back to "." (our
    CWD) or "" (which would resolve to "/.unsandbox"). *)
let get_home_dir () =
  match (try Some (Sys.getenv "HOME") with Not_found -> None) with
  | Some h when h <> "" -> Some h
  | _ -> None

(** Get languages cache file path; None when HOME is unset or empty *)
let get_languages_cache_path () =
  match get_home_dir () with
  | Some home -> Some (Filename.concat home ".unsandbox/languages.json")
  | None -> None

(** Load languages from cache if valid *)
let load_languages_cache () =
  match get_languages_cache_path () with
  | None -> None
  | Some cache_path ->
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

(** Write content to path with mode 0600, atomically: refuse a symlinked
    target, write a random O_EXCL temp (0600) in our same directory, fsync,
    then rename over path. Our temp is removed on any failure. Optional
    ~mode (e.g. 0o700 for an executable bootstrap) is set on our temp fd
    before our rename. *)
let write_private_file ?(mode = 0o600) path content =
  (match (try Some (Unix.lstat path) with Unix.Unix_error (Unix.ENOENT, _, _) -> None) with
   | Some { Unix.st_kind = Unix.S_LNK; _ } ->
     raise (Sys_error (path ^ ": refusing to write through a symlink"))
   | _ -> ());
  let dir = Filename.dirname path in
  let base = Filename.basename path in
  let rng = Random.State.make_self_init () in
  let rec open_temp tries =
    let tmp = Filename.concat dir
        (Printf.sprintf ".%s.%d.%08x.tmp" base (Unix.getpid ()) (Random.State.bits rng)) in
    match Unix.openfile tmp [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC] 0o600 with
    | fd -> (tmp, fd)
    | exception Unix.Unix_error (Unix.EEXIST, _, _) when tries > 0 -> open_temp (tries - 1)
  in
  let (tmp, fd) = open_temp 16 in
  try
    let len = String.length content in
    let rec write_all off =
      if off < len then write_all (off + Unix.single_write_substring fd content off (len - off))
    in
    write_all 0;
    Unix.fchmod fd mode;
    (try Unix.fsync fd with Unix.Unix_error _ -> ());
    Unix.close fd;
    Sys.rename tmp path
  with e ->
    (try Unix.close fd with Unix.Unix_error _ -> ());
    (try Sys.remove tmp with Sys_error _ -> ());
    raise e

(** Save languages to cache *)
let save_languages_cache languages_json =
  match get_languages_cache_path () with
  | None -> ()
  | Some cache_path ->
  let cache_dir = Filename.dirname cache_path in
  (try Unix.mkdir cache_dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  let timestamp = int_of_float (Unix.time ()) in
  let cache_content = Printf.sprintf "{\"languages\":%s,\"timestamp\":%d}" languages_json timestamp in
  (* Refuses symlinks; random O_EXCL 0600 temp + rename *)
  (try write_private_file cache_path cache_content
   with Sys_error _ | Unix.Unix_error _ -> ())

(* ============================================================================
   Credentials Management
   ============================================================================ *)

(** Global account index set by --account N CLI flag; -1 means not set *)
let cli_account_index = ref (-1)

(** Global target OS set by --os OS CLI flag; None means not set (API default linux) *)
let cli_os : string option ref = ref None

(** --domains a.com,b.com for `service` create -> "custom_domains":[...] *)
let cli_service_domains : string option ref = ref None

(** `service --fork ID [--no-start] [--json]` CLI state *)
let cli_fork_id : string option ref = ref None
let cli_fork_no_start : bool ref = ref false
let cli_fork_json : bool ref = ref false

(** `service --cron*` CLI state *)
let cli_cron_mode : string option ref = ref None
let cli_cron_id : string option ref = ref None
let cli_cron_schedule : string option ref = ref None
let cli_cron_command : string option ref = ref None
let cli_max_unattended : int option ref = ref None

(** `session|service --snapshot ID [--snapshot-name N] [--hot]`: live
    snapshot creation; --hot sends "hot": true (no freeze while snapshotting) *)
let cli_snapshot_id : string option ref = ref None
let cli_snapshot_name : string option ref = ref None
let cli_snapshot_hot : bool ref = ref false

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
     | Ok v -> Printf.sprintf ",\"os\":\"%s\"" (escape_json v)
     | Error msg -> failwith msg)

(** Validate a resource ID (job, session, service, snapshot, image) before
    it is placed in a URL path. Accepts 1..256 chars from A-Z a-z 0-9 . _ -
    and rejects any ".." sequence. Returns the ID unchanged.
    @raise Invalid_argument "Invalid resource ID: X" otherwise *)
let validate_resource_id id =
  let n = String.length id in
  let ok_char = function
    | 'A'..'Z' | 'a'..'z' | '0'..'9' | '.' | '_' | '-' -> true
    | _ -> false in
  let bad = ref (n = 0 || n > 256) in
  String.iteri (fun i c ->
    if not (ok_char c) || (c = '.' && i + 1 < n && id.[i + 1] = '.') then bad := true) id;
  if !bad then invalid_arg ("Invalid resource ID: " ^ String.escaped id);
  id

(** CLI wrapper for [validate_resource_id]: prints our error and exits 1 *)
let cli_resource_id id =
  try validate_resource_id id with Invalid_argument msg ->
    Printf.fprintf stderr "%sError: %s (expected 1-256 chars of A-Z a-z 0-9 . _ -)%s\n" red msg reset;
    exit 1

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
      if account_index >= 0 && account_index < List.length accounts then
        Some (List.nth accounts account_index)
      else None
    with _ -> None
  else None

(** Get credentials from config file ~/.unsandbox/accounts.csv *)
let get_credentials_from_file ?(account_index=0) () =
  let from_home = match get_home_dir () with
    | Some home -> load_csv_at (Filename.concat home ".unsandbox/accounts.csv") account_index
    | None -> None in
  match from_home with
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
          try
            let n = int_of_string (String.trim (Sys.getenv "UNSANDBOX_ACCOUNT")) in
            if n >= 0 then n else 0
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

(** Quote a value for a curl -K config file: wrap in double quotes, escape
    backslash and double quote, and drop CR, LF and every other control
    character so a value can never start a new config directive. *)
let config_quote v =
  let b = Buffer.create (String.length v + 2) in
  Buffer.add_char b '"';
  String.iter (fun c ->
      match c with
      | '"' | '\\' -> Buffer.add_char b '\\'; Buffer.add_char b c
      | c when Char.code c < 0x20 || Char.code c = 0x7f -> ()
      | c -> Buffer.add_char b c) v;
  Buffer.add_char b '"';
  Buffer.contents b

(** One curl -K config line sending header [h] *)
let config_header h = "header = " ^ config_quote h ^ "\n"

(** Build authentication headers for an HTTP request as curl -K config text.
    Credentials never go on the curl command line (visible to every local
    user via ps); curl_request writes this text to a private 0600 file. *)
let build_auth_headers public_key secret_key method_ path body =
  let timestamp = string_of_int (int_of_float (Unix.time ())) in
  let signature = make_signature secret_key timestamp method_ path body in
  config_header ("Authorization: Bearer " ^ public_key)
  ^ config_header ("X-Timestamp: " ^ timestamp)
  ^ config_header ("X-Signature: " ^ signature)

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
    --data-binary from a private temp file and [config] (auth / sudo header
    lines from build_auth_headers) is read via -K from a private 0600 temp
    file, so secrets never appear on the command line. Temp files are
    removed even if curl fails. Captures the status code via -w and response
    headers via -D, then raises [Api_error] on 402 / 429.
    Never follows redirects (no -L). Returns (status, body). *)
let curl_request ?data ?config args =
  let hdr_file = write_private_temp "un_ocaml_resp" ".hdr" "" in
  let data_file = ref None in
  let config_file = ref None in
  let cleanup () =
    (try Sys.remove hdr_file with _ -> ());
    (match !data_file with Some p -> (try Sys.remove p with _ -> ()) | None -> ());
    (match !config_file with Some p -> (try Sys.remove p with _ -> ()) | None -> ()) in
  let (output, headers) = Fun.protect ~finally:cleanup (fun () ->
    (match data with
     | Some d -> data_file := Some (write_private_temp "un_ocaml_body" ".dat" d)
     | None -> ());
    (match config with
     | Some c -> config_file := Some (write_private_temp "un_ocaml_cfg" ".cfg" c)
     | None -> ());
    let data_arg = match !data_file with
      | Some p -> " --data-binary @" ^ Filename.quote p
      | None -> "" in
    let config_arg = match !config_file with
      | Some p -> " -K " ^ Filename.quote p
      | None -> "" in
    let cmd = Printf.sprintf "curl -s --connect-timeout 30 --max-time 120 -D %s -w '\\n%%{http_code}'%s%s%s"
      (Filename.quote hdr_file) config_arg args data_arg in
    let ic = Unix.open_process_in cmd in
    let output = (try read_channel ic with e -> ignore (Unix.close_process_in ic); raise e) in
    let _ = Unix.close_process_in ic in
    let headers = try read_file hdr_file with _ -> "" in
    (output, headers)) in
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

(** Raise [Api_error] on any non-2xx status (402 / 429 already raised by
    curl_request); the API's error / message text becomes our message. *)
let check_http_status status body =
  if status < 200 || status >= 300 then begin
    let detail = match extract_json_value body "error" with
      | Some e when String.trim e <> "" -> unescape_json e
      | _ ->
        (match extract_json_value body "message" with
         | Some m when String.trim m <> "" -> unescape_json m
         | _ -> String.trim body) in
    let message = if detail = "" then Printf.sprintf "HTTP %d" status
      else Printf.sprintf "HTTP %d - %s" status detail in
    raise (Api_error { status; message; url = None; retry_after = None })
  end

(** Make authenticated POST request to API *)
let api_post ?public_key ?secret_key endpoint json =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "POST" endpoint json in
  let (status, output) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X POST %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  check_clock_drift output;
  check_http_status status output;
  output

(** Make authenticated GET request to API *)
let api_get ?public_key ?secret_key endpoint =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "GET" endpoint "" in
  let (status, output) = curl_request ~config:auth_headers (Printf.sprintf " %s" (Filename.quote (api_base ^ endpoint))) in
  check_clock_drift output;
  check_http_status status output;
  output

(** Make authenticated DELETE request to API *)
let api_delete ?public_key ?secret_key endpoint =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "DELETE" endpoint "" in
  let (status, output) = curl_request ~config:auth_headers (Printf.sprintf " -X DELETE %s" (Filename.quote (api_base ^ endpoint))) in
  check_clock_drift output;
  check_http_status status output;
  output

(** Make authenticated PUT JSON request to API *)
let api_put_json ?public_key ?secret_key endpoint json =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "PUT" endpoint json in
  let (status, output) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PUT %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  check_clock_drift output;
  check_http_status status output;
  output

(** Result type for sudo challenge operations *)
type sudo_result = SudoSuccess of string | SudoError of string | SudoCancelled

(** Handle 428 sudo OTP challenge - prompts user for OTP and retries the request *)
let handle_sudo_challenge response method_ endpoint body =
  let challenge_id = extract_json_value response "challenge_id" in

  (* Never read an OTP from piped stdin: refuse rather than hang or
     consume script input as the code. *)
  if not (Unix.isatty Unix.stdin) then begin
    Printf.fprintf stderr
      "%sError: sudo OTP required but stdin is not a terminal; re-run interactively%s\n" red reset;
    SudoCancelled
  end else begin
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

    (* Sudo headers join the auth headers in the private (0600) curl_request
       -K config file, never its command line where any local user could
       read them via ps. *)
    let config =
      auth_headers
      ^ config_header ("X-Sudo-OTP: " ^ otp)
      ^ (match challenge_id with
         | Some cid -> config_header ("X-Sudo-Challenge: " ^ cid)
         | None -> "") in
    let (retry_status, retry_output) =
      match method_ with
      | "DELETE" ->
        curl_request ~config (Printf.sprintf " -X DELETE %s" (Filename.quote (api_base ^ endpoint)))
      | "POST" ->
        curl_request ~data:body ~config
          (Printf.sprintf " -X POST %s -H 'Content-Type: application/json'"
             (Filename.quote (api_base ^ endpoint)))
      | _ ->
        curl_request ~config (Printf.sprintf " %s" (Filename.quote (api_base ^ endpoint)))
    in

    if retry_status >= 200 && retry_status < 300 then
      SudoSuccess retry_output
    else
      SudoError retry_output
  end
  end

(** Make authenticated DELETE request with 428 handling *)
let api_delete_with_sudo ?public_key ?secret_key endpoint =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "DELETE" endpoint "" in
  let (http_code, body) = curl_request ~config:auth_headers (Printf.sprintf " -X DELETE %s" (Filename.quote (api_base ^ endpoint))) in

  check_clock_drift body;

  if http_code = 428 then
    handle_sudo_challenge body "DELETE" endpoint ""
  else if http_code >= 200 && http_code < 300 then
    SudoSuccess body
  else
    SudoError body

(** Make authenticated POST request with 428 handling *)
let api_post_with_sudo ?public_key ?secret_key endpoint json =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "POST" endpoint json in
  let (http_code, body) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X POST %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in

  check_clock_drift body;

  if http_code = 428 then
    handle_sudo_challenge body "POST" endpoint json
  else if http_code >= 200 && http_code < 300 then
    SudoSuccess body
  else
    SudoError body

(* ============================================================================
   Library API - Core Execution Functions
   ============================================================================ *)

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
  let response = api_get ?public_key ?secret_key (Printf.sprintf "/jobs/%s" (validate_resource_id job_id)) in

  let status = match extract_json_value response "status" with Some s -> s | None -> "unknown" in
  let terminal = List.mem status ["completed"; "failed"; "timeout"; "cancelled"] in
  let result = if terminal then
    let stdout_val = match extract_result_value response "stdout" with Some s -> unescape_json s | None -> "" in
    let stderr_val = match extract_result_value response "stderr" with Some s -> unescape_json s | None -> "" in
    let exit_code = match extract_result_int response "exit_code" with Some i -> i | None -> 0 in
    (* failed / timeout / cancelled is never a success, whatever exit_code says *)
    let exit_code = if status <> "completed" && exit_code = 0 then 1 else exit_code in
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
        let failed_status = List.mem job.status ["failed"; "timeout"; "cancelled"] in
        match job.result with
        | Some result ->
          let exit_code = if failed_status && result.exit_code = 0 then 1 else result.exit_code in
          { result with exit_code; success = (exit_code = 0 && not failed_status) }
        | None -> { success = false; stdout = ""; stderr = ""; exit_code = 1; job_id = Some job_id }
      else
        poll (i + 1)
    end
  in
  poll 0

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
      Printf.sprintf "\"%s\":\"%s\"" (escape_json k) (escape_json v)) opts.env)) ^ "}"
  in
  let input_files_json = build_input_files_json_specs
    (List.map (fun f -> (f, false)) opts.input_files @ List.map (fun f -> (f, true)) opts.input_file_paths) in
  let artifacts_json = if opts.return_artifacts then ",\"return_artifact\":true" else "" in
  let network_json = Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json opts.network_mode) in
  let vcpu_json = Printf.sprintf ",\"vcpu\":%d" opts.vcpu in
  let ttl_json = Printf.sprintf ",\"ttl\":%d" opts.ttl in

  let json = Printf.sprintf "{\"language\":\"%s\",\"code\":\"%s\"%s%s%s%s%s%s%s}"
    (escape_json language) (escape_json code) env_json input_files_json artifacts_json network_json vcpu_json ttl_json os_json in

  let response = api_post ?public_key ?secret_key "/execute" json in

  let stdout_val = match extract_result_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_result_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_result_int response "exit_code" with Some i -> i | None -> 0 in
  let job_id = extract_json_value response "job_id" in
  let pending = match extract_json_value response "status" with
    | Some ("pending" | "running" | "queued") -> true | _ -> false in

  (* HTTP 202: a job_id without stdout (or a pending/running/queued status) means our
     job is still running - poll it to a terminal state rather than return a
     fake empty success *)
  match job_id with
  | Some jid when jid <> "" && (pending || extract_result_value response "stdout" = None) ->
    wait ?public_key ?secret_key jid
  | _ ->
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
      Printf.sprintf "\"%s\":\"%s\"" (escape_json k) (escape_json v)) opts.env)) ^ "}"
  in
  let input_files_json = build_input_files_json_specs
    (List.map (fun f -> (f, false)) opts.input_files @ List.map (fun f -> (f, true)) opts.input_file_paths) in
  let artifacts_json = if opts.return_artifacts then ",\"return_artifact\":true" else "" in
  let network_json = Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json opts.network_mode) in
  let vcpu_json = Printf.sprintf ",\"vcpu\":%d" opts.vcpu in
  let ttl_json = Printf.sprintf ",\"ttl\":%d" opts.ttl in

  let json = Printf.sprintf "{\"language\":\"%s\",\"code\":\"%s\"%s%s%s%s%s%s%s}"
    (escape_json language) (escape_json code) env_json input_files_json artifacts_json network_json vcpu_json ttl_json os_json in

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
  let (_, response) = curl_request ~config:auth_headers ~data:code
    (Printf.sprintf " -X POST %s -H 'Content-Type: text/plain'" (Filename.quote (api_base ^ endpoint))) in
  check_clock_drift response;

  let stdout_val = match extract_result_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_result_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_result_int response "exit_code" with Some i -> i | None -> 0 in
  let job_id = extract_json_value response "job_id" in
  let pending = match extract_json_value response "status" with
    | Some ("pending" | "running" | "queued") -> true | _ -> false in

  (* HTTP 202: a job_id without stdout (or a pending/running/queued status) means our
     job is still running - poll it to a terminal state rather than return a
     fake empty success *)
  match job_id with
  | Some jid when jid <> "" && (pending || extract_result_value response "stdout" = None) ->
    wait ?public_key ?secret_key jid
  | _ ->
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
  let (_, response) = curl_request ~config:auth_headers ~data:code
    (Printf.sprintf " -X POST %s -H 'Content-Type: text/plain'" (Filename.quote (api_base ^ endpoint))) in
  check_clock_drift response;

  let job_id = match extract_json_value response "job_id" with Some s -> s | None -> "" in
  let status = match extract_json_value response "status" with Some s -> s | None -> "pending" in

  { job_id; status; result = None }


(**
   Cancel a running job.

   @param job_id Job ID to cancel
   @param public_key API public key (optional)
   @param secret_key API secret key (optional)
   @return Partial result with output collected before cancellation
*)
let cancel_job ?public_key ?secret_key job_id =
  let response = api_delete ?public_key ?secret_key (Printf.sprintf "/jobs/%s" (validate_resource_id job_id)) in

  let stdout_val = match extract_result_value response "stdout" with Some s -> unescape_json s | None -> "" in
  let stderr_val = match extract_result_value response "stderr" with Some s -> unescape_json s | None -> "" in
  let exit_code = match extract_result_int response "exit_code" with Some i -> i | None -> 137 in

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
  file_to_lang filename

(** List all sessions *)
let session_list ?public_key ?secret_key () =
  api_get ?public_key ?secret_key "/sessions"

(** Get session details *)
let session_get ?public_key ?secret_key session_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/sessions/%s" (validate_resource_id session_id))

(** Create a new session *)
let session_create ?public_key ?secret_key ?(shell="bash") ?network ?vcpu ?multiplexer ?os () =
  let os_json = os_json os in
  let network_json = match network with Some n -> Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json n) | None -> "" in
  let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
  let multiplexer_json = match multiplexer with
    | Some m when String.length m > 0 -> Printf.sprintf ",\"multiplexer\":\"%s\"" (escape_json m)
    | _ -> ""
  in
  let json = Printf.sprintf "{\"shell\":\"%s\"%s%s%s%s}" (escape_json shell) network_json vcpu_json multiplexer_json os_json in
  let response = api_post ?public_key ?secret_key "/sessions" json in
  extract_id response "session_id"

(** Destroy a session *)
let session_destroy ?public_key ?secret_key session_id =
  let response = api_delete ?public_key ?secret_key (Printf.sprintf "/sessions/%s" (validate_resource_id session_id)) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Freeze a session *)
let session_freeze ?public_key ?secret_key session_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/freeze" (validate_resource_id session_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unfreeze a session *)
let session_unfreeze ?public_key ?secret_key session_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/unfreeze" (validate_resource_id session_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Boost session resources *)
let session_boost ?public_key ?secret_key session_id vcpu =
  if vcpu < 1 then invalid_arg (Printf.sprintf "Invalid vcpu: %d (expected a positive integer)" vcpu);
  let json = Printf.sprintf "{\"vcpu\":%d}" vcpu in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/boost" (validate_resource_id session_id)) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unboost session (return to default resources) *)
let session_unboost ?public_key ?secret_key session_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/unboost" (validate_resource_id session_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** A job_id from a response, safe for a URL path: 1..256 chars of A-Z a-z 0-9 _ - *)
let is_safe_job_id id =
  let n = String.length id in
  let ok = ref (n > 0 && n <= 256) in
  String.iter (fun c ->
    match c with
    | 'A'..'Z' | 'a'..'z' | '0'..'9' | '_' | '-' -> ()
    | _ -> ok := false) id;
  !ok

(** Result of POST /services/:id/execute or /sessions/:id/execute. An async run
    answers 202 {job_id} without stdout; we then poll GET /jobs/:job_id ([wait])
    until terminal.
    @raise Invalid_argument on an unsafe job_id
    @raise Failure if polling gives up *)
let service_execute_result ?public_key ?secret_key response =
  let status = extract_json_value response "status" in
  let terminal_status = match status with
    | Some s -> List.mem s ["completed"; "failed"; "timeout"; "cancelled"]
    | None -> false in
  let pending_status = match status with
    | Some s -> List.mem s ["pending"; "running"; "queued"]
    | None -> false in
  match extract_json_value response "job_id" with
  | Some job_id when not terminal_status && (not (has_json_key response "stdout") || pending_status) ->
    if not (is_safe_job_id job_id) then
      invalid_arg ("Invalid job_id in service execute response: " ^ String.escaped job_id);
    wait ?public_key ?secret_key job_id
  | _ ->
    let stdout_val = match extract_result_value response "stdout" with Some s -> unescape_json s | None -> "" in
    let stderr_val = match extract_result_value response "stderr" with Some s -> unescape_json s | None -> "" in
    let raw_exit_code = match extract_result_int response "exit_code" with Some i -> i | None -> 0 in
    let failed_status = match status with
      | Some s -> List.mem s ["failed"; "timeout"; "cancelled"]
      | None -> false in
    let exit_code = if failed_status && raw_exit_code = 0 then 1 else raw_exit_code in
    { success = (exit_code = 0 && not failed_status); stdout = stdout_val; stderr = stderr_val; exit_code; job_id = None }

(** CLI form of [service_execute_result]: a bad job_id or a poll that gives up
    is reported on stderr with exit 1, never an empty success *)
let cli_service_execute_result response =
  try service_execute_result response with
  | Invalid_argument msg | Failure msg ->
    Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
    exit 1

(** Execute a command in a session *)
let session_execute ?public_key ?secret_key session_id command =
  let json = Printf.sprintf "{\"language\":\"bash\",\"code\":\"%s\"}" (escape_json command) in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/execute" (validate_resource_id session_id)) json in
  service_execute_result ?public_key ?secret_key response

(* ============================================================================
   Library API - Services (17)
   ============================================================================ *)

(** List all services *)
let service_list ?public_key ?secret_key () =
  api_get ?public_key ?secret_key "/services"

(** Get service details *)
let service_get ?public_key ?secret_key service_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/services/%s" (validate_resource_id service_id))

(** Validate a ports CSV such as "80,443": every entry must be decimal
    digits in 1..65535 (whitespace around entries is ignored). Returns the
    normalized CSV, safe to splice into a JSON array.
    @raise Invalid_argument "Invalid ports: X" otherwise *)
let validate_ports p =
  let bad () = invalid_arg ("Invalid ports: " ^ p) in
  let check s =
    let s = String.trim s in
    if s = "" || String.length s > 5 then bad ();
    String.iter (fun c -> if c < '0' || c > '9' then bad ()) s;
    let n = int_of_string s in
    if n < 1 || n > 65535 then bad ();
    string_of_int n in
  String.concat "," (List.map check (String.split_on_char ',' p))

(** CLI wrapper for [validate_ports]: prints our error and exits 1 *)
let cli_ports p =
  try validate_ports p with Invalid_argument msg ->
    Printf.fprintf stderr "%sError: %s (expected comma-separated ports 1-65535)%s\n" red msg reset;
    exit 1

(** Create a new service *)
let service_create ?public_key ?secret_key name ?ports ?bootstrap ?network ?vcpu ?os ?domains () =
  let os_json = os_json os in
  let domains_json = match domains with
    | Some ds ->
      let ds = List.filter (fun x -> x <> "") (List.map String.trim ds) in
      if ds = [] then ""
      else Printf.sprintf ",\"custom_domains\":[%s]"
          (String.concat "," (List.map (fun x -> Printf.sprintf "\"%s\"" (escape_json x)) ds))
    | None -> "" in
  let ports_json = match ports with Some p -> Printf.sprintf ",\"ports\":[%s]" (validate_ports p) | None -> "" in
  let bootstrap_json = match bootstrap with Some b -> Printf.sprintf ",\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
  let network_json = match network with Some n -> Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json n) | None -> "" in
  let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
  let json = Printf.sprintf "{\"name\":\"%s\"%s%s%s%s%s%s}" (escape_json name) ports_json bootstrap_json network_json vcpu_json domains_json os_json in
  let response = api_post ?public_key ?secret_key "/services" json in
  extract_id response "service_id"

(** Destroy a service *)
let service_destroy ?public_key ?secret_key service_id =
  match api_delete_with_sudo ?public_key ?secret_key (Printf.sprintf "/services/%s" (validate_resource_id service_id)) with
  | SudoSuccess _ -> true
  | _ -> false

(** Freeze a service *)
let service_freeze ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/freeze" (validate_resource_id service_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unfreeze a service *)
let service_unfreeze ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/unfreeze" (validate_resource_id service_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Lock a service *)
let service_lock ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/lock" (validate_resource_id service_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unlock a service *)
let service_unlock ?public_key ?secret_key service_id =
  match api_post_with_sudo ?public_key ?secret_key (Printf.sprintf "/services/%s/unlock" (validate_resource_id service_id)) "{}" with
  | SudoSuccess _ -> true
  | _ -> false

(** Set unfreeze-on-demand for a service *)
let service_set_unfreeze_on_demand ?public_key ?secret_key service_id enabled =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let enabled_str = if enabled then "true" else "false" in
  let json = Printf.sprintf "{\"unfreeze_on_demand\":%s}" enabled_str in
  let endpoint = Printf.sprintf "/services/%s" (validate_resource_id service_id) in
  let auth_headers = build_auth_headers pk sk "PATCH" endpoint json in
  let (_, response) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PATCH %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Set show-freeze-page for a service *)
let service_set_show_freeze_page ?public_key ?secret_key service_id enabled =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let enabled_str = if enabled then "true" else "false" in
  let json = Printf.sprintf "{\"show_freeze_page\":%s}" enabled_str in
  let endpoint = Printf.sprintf "/services/%s" (validate_resource_id service_id) in
  let auth_headers = build_auth_headers pk sk "PATCH" endpoint json in
  let (_, response) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PATCH %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Fork an existing service (POST /services/:id/fork) *)
let service_fork ?public_key ?secret_key service_id ?name ?ports ?vcpu ?network ?start () =
  let sid = validate_resource_id service_id in
  let parts = ref [] in
  (match name with
   | Some n when n <> "" ->
     parts := Printf.sprintf "\"name\":\"%s\"" (escape_json n) :: !parts
   | _ -> ());
  (match ports with
   | Some p ->
     parts := Printf.sprintf "\"ports\":[%s]" (validate_ports p) :: !parts
   | None -> ());
  (match vcpu with
   | Some v ->
     if v < 1 || v > 8 then
       invalid_arg (Printf.sprintf "Invalid vcpu: %d (expected integer 1-8)" v);
     parts := Printf.sprintf "\"vcpu\":%d" v :: !parts
   | None -> ());
  (match network with
   | Some net when net <> "" ->
     if net <> "zerotrust" && net <> "semitrusted" then
       invalid_arg (Printf.sprintf "Invalid network_mode: %s (expected zerotrust or semitrusted)" net);
     parts := Printf.sprintf "\"network_mode\":\"%s\"" net :: !parts
   | _ -> ());
  (match start with
   | Some b ->
     parts := Printf.sprintf "\"start\":%s" (if b then "true" else "false") :: !parts
   | None -> ());
  let json = "{" ^ String.concat "," (List.rev !parts) ^ "}" in
  api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/fork" sid) json

(** Validate max_unattended value (1..100) *)
let validate_max_unattended n =
  if n < 1 || n > 100 then
    invalid_arg (Printf.sprintf "Invalid max_unattended: %d (expected integer 1-100)" n);
  n

(** Get service cron configuration (GET /services/:id/cron) *)
let service_cron_get ?public_key ?secret_key service_id =
  let sid = validate_resource_id service_id in
  api_get ?public_key ?secret_key (Printf.sprintf "/services/%s/cron" sid)

(** Set service cron entry (PUT /services/:id/cron) *)
let service_cron_set ?public_key ?secret_key service_id schedule command ?max_unattended () =
  let sid = validate_resource_id service_id in
  if String.trim schedule = "" then
    invalid_arg "Invalid cron schedule: must not be empty";
  if String.trim command = "" then
    invalid_arg "Invalid cron command: must not be empty";
  let max_part = match max_unattended with
    | Some n -> Printf.sprintf ",\"max_unattended\":%d" (validate_max_unattended n)
    | None -> ""
  in
  let json = Printf.sprintf "{\"entries\":[{\"schedule\":\"%s\",\"command\":\"%s\"}]%s}"
    (escape_json schedule) (escape_json command) max_part in
  api_put_json ?public_key ?secret_key (Printf.sprintf "/services/%s/cron" sid) json

(** Sync service crontab (PUT /services/:id/cron) *)
let service_cron_sync ?public_key ?secret_key service_id ?max_unattended () =
  let sid = validate_resource_id service_id in
  let max_part = match max_unattended with
    | Some n -> Printf.sprintf ",\"max_unattended\":%d" (validate_max_unattended n)
    | None -> ""
  in
  let json = Printf.sprintf "{\"sync_crontab\":true%s}" max_part in
  api_put_json ?public_key ?secret_key (Printf.sprintf "/services/%s/cron" sid) json

(** Clear service cron configuration (DELETE /services/:id/cron) *)
let service_cron_clear ?public_key ?secret_key service_id =
  let sid = validate_resource_id service_id in
  api_delete ?public_key ?secret_key (Printf.sprintf "/services/%s/cron" sid)

(** Redeploy a service *)
let service_redeploy ?public_key ?secret_key service_id ?bootstrap () =
  let bootstrap_json = match bootstrap with Some b -> Printf.sprintf "\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
  let json = "{" ^ bootstrap_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/redeploy" (validate_resource_id service_id)) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Get service logs *)
let service_logs ?public_key ?secret_key ?(all_logs=false) service_id =
  let endpoint = if all_logs
    then Printf.sprintf "/services/%s/logs?all=true" (validate_resource_id service_id)
    else Printf.sprintf "/services/%s/logs" (validate_resource_id service_id)
  in
  api_get ?public_key ?secret_key endpoint

(** Execute a command in a service *)
let service_execute ?public_key ?secret_key ?timeout_ms service_id command =
  let timeout_json = match timeout_ms with
    | Some t when t <= 0 -> invalid_arg (Printf.sprintf "timeout must be a positive integer (got %d)" t)
    | Some t -> Printf.sprintf ",\"timeout\":%d" t
    | None -> "" in
  let json = Printf.sprintf "{\"command\":\"%s\"%s}" (escape_json command) timeout_json in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/execute" (validate_resource_id service_id)) json in
  service_execute_result ?public_key ?secret_key response

(** Get service environment vault *)
let service_env_get_lib ?public_key ?secret_key service_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/services/%s/env" (validate_resource_id service_id))

(** Set service environment vault *)
let service_env_set_lib ?public_key ?secret_key service_id env_content =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let endpoint = Printf.sprintf "/services/%s/env" (validate_resource_id service_id) in
  let auth_headers = build_auth_headers pk sk "PUT" endpoint env_content in
  let (code, _) = curl_request ~config:auth_headers ~data:env_content
    (Printf.sprintf " -X PUT %s -H 'Content-Type: text/plain'" (Filename.quote (api_base ^ endpoint))) in
  code >= 200 && code < 300

(** Delete service environment vault *)
let service_env_delete_lib ?public_key ?secret_key service_id =
  let response = api_delete ?public_key ?secret_key (Printf.sprintf "/services/%s/env" (validate_resource_id service_id)) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Export service environment vault *)
let service_env_export_lib ?public_key ?secret_key service_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/env/export" (validate_resource_id service_id)) "{}" in
  match extract_json_value response "env" with
  | Some env -> unescape_json env
  | None ->
    (match extract_json_value response "content" with
     | Some content -> unescape_json content
     | None -> "")

(** Resize a service *)
let service_resize ?public_key ?secret_key service_id vcpu =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let json = Printf.sprintf "{\"vcpu\":%d}" vcpu in
  let endpoint = Printf.sprintf "/services/%s" (validate_resource_id service_id) in
  let auth_headers = build_auth_headers pk sk "PATCH" endpoint json in
  let (_, response) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PATCH %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(* ============================================================================
   Library API - Snapshots (9)
   ============================================================================ *)

(** List all snapshots *)
let snapshot_list ?public_key ?secret_key () =
  api_get ?public_key ?secret_key "/snapshots"

(** Get snapshot details *)
let snapshot_get ?public_key ?secret_key snapshot_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/snapshots/%s" (validate_resource_id snapshot_id))

(** Create a snapshot of a session *)
let snapshot_session ?public_key ?secret_key ?name ?(hot=false) session_id =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"," (escape_json n) | None -> "" in
  let hot_json = if hot then "\"hot\":true" else "\"hot\":false" in
  let json = "{" ^ name_json ^ hot_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/sessions/%s/snapshot" (validate_resource_id session_id)) json in
  extract_json_value response "id"

(** Create a snapshot of a service *)
let snapshot_service ?public_key ?secret_key ?name ?(hot=false) service_id =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"," (escape_json n) | None -> "" in
  let hot_json = if hot then "\"hot\":true" else "\"hot\":false" in
  let json = "{" ^ name_json ^ hot_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/services/%s/snapshot" (validate_resource_id service_id)) json in
  extract_json_value response "id"

(** Restore from a snapshot *)
let snapshot_restore ?public_key ?secret_key snapshot_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/restore" (validate_resource_id snapshot_id)) "{}" in
  extract_json_value response "id"

(** Delete a snapshot *)
let snapshot_delete ?public_key ?secret_key snapshot_id =
  match api_delete_with_sudo ?public_key ?secret_key (Printf.sprintf "/snapshots/%s" (validate_resource_id snapshot_id)) with
  | SudoSuccess _ -> true
  | _ -> false

(** Lock a snapshot *)
let snapshot_lock ?public_key ?secret_key snapshot_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/lock" (validate_resource_id snapshot_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unlock a snapshot *)
let snapshot_unlock ?public_key ?secret_key snapshot_id =
  match api_post_with_sudo ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/unlock" (validate_resource_id snapshot_id)) "{}" with
  | SudoSuccess _ -> true
  | _ -> false

(** Clone a snapshot to create a new session or service *)
let snapshot_clone ?public_key ?secret_key snapshot_id ~clone_type ?name ?ports ?shell () =
  let type_json = Printf.sprintf "\"type\":\"%s\"" (escape_json clone_type) in
  let name_json = match name with Some n -> Printf.sprintf ",\"name\":\"%s\"" (escape_json n) | None -> "" in
  let ports_json = match ports with Some p -> Printf.sprintf ",\"ports\":[%s]" (validate_ports p) | None -> "" in
  let shell_json = match shell with Some s -> Printf.sprintf ",\"shell\":\"%s\"" (escape_json s) | None -> "" in
  let json = "{" ^ type_json ^ name_json ^ ports_json ^ shell_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/snapshots/%s/clone" (validate_resource_id snapshot_id)) json in
  match extract_json_value response "service_id" with
  | Some _ as id -> id
  | None ->
    (match extract_json_value response "session_id" with
     | Some _ as id -> id
     | None -> extract_json_value response "id")

(* ============================================================================
   Library API - Images (13)
   ============================================================================ *)

(** List images *)
let image_list ?public_key ?secret_key ?filter () =
  let endpoint = match filter with
    | Some ("owned" | "shared" | "public" as f) -> "/images/" ^ f
    | Some f when f <> "" -> invalid_arg ("Invalid image filter: " ^ String.escaped f ^ " (expected owned, shared, or public)")
    | _ -> "/images" in
  api_get ?public_key ?secret_key endpoint

(** Get image details *)
let image_get ?public_key ?secret_key image_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/images/%s" (validate_resource_id image_id))

(** Publish an image *)
let image_publish ?public_key ?secret_key source_type source_id ?name ?description () =
  let name_json = match name with Some n -> Printf.sprintf ",\"name\":\"%s\"" (escape_json n) | None -> "" in
  let desc_json = match description with Some d -> Printf.sprintf ",\"description\":\"%s\"" (escape_json d) | None -> "" in
  let json = Printf.sprintf "{\"source_type\":\"%s\",\"source_id\":\"%s\"%s%s}" (escape_json source_type) (escape_json source_id) name_json desc_json in
  let response = api_post ?public_key ?secret_key "/images" json in
  extract_id response "job_id"

(** Delete an image *)
let image_delete ?public_key ?secret_key image_id =
  match api_delete_with_sudo ?public_key ?secret_key (Printf.sprintf "/images/%s" (validate_resource_id image_id)) with
  | SudoSuccess _ -> true
  | _ -> false

(** Lock an image *)
let image_lock ?public_key ?secret_key image_id =
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/lock" (validate_resource_id image_id)) "{}" in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Unlock an image *)
let image_unlock ?public_key ?secret_key image_id =
  match api_post_with_sudo ?public_key ?secret_key (Printf.sprintf "/images/%s/unlock" (validate_resource_id image_id)) "{}" with
  | SudoSuccess _ -> true
  | _ -> false

(** Set image visibility *)
let image_set_visibility ?public_key ?secret_key image_id visibility =
  let json = Printf.sprintf "{\"visibility\":\"%s\"}" (escape_json visibility) in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/visibility" (validate_resource_id image_id)) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Grant access to an image *)
let image_grant_access ?public_key ?secret_key image_id trusted_api_key =
  let json = Printf.sprintf "{\"api_key\":\"%s\"}" (escape_json trusted_api_key) in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/grant" (validate_resource_id image_id)) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Revoke access to an image *)
let image_revoke_access ?public_key ?secret_key image_id trusted_api_key =
  let json = Printf.sprintf "{\"api_key\":\"%s\"}" (escape_json trusted_api_key) in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/revoke" (validate_resource_id image_id)) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** List trusted API keys for an image *)
let image_list_trusted ?public_key ?secret_key image_id =
  api_get ?public_key ?secret_key (Printf.sprintf "/images/%s/trusted" (validate_resource_id image_id))

(** Transfer image ownership *)
let image_transfer ?public_key ?secret_key image_id to_api_key =
  let json = Printf.sprintf "{\"to_api_key\":\"%s\"}" (escape_json to_api_key) in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/transfer" (validate_resource_id image_id)) json in
  not (String.length response > 0 && Str.string_match (Str.regexp ".*\"error\"") response 0)

(** Spawn a service from an image *)
let image_spawn ?public_key ?secret_key image_id ?name ?ports ?bootstrap ?network () =
  let fields = List.filter (fun s -> s <> "") [
    (match name with Some n -> Printf.sprintf "\"name\":\"%s\"" (escape_json n) | None -> "");
    (match ports with Some p -> Printf.sprintf "\"ports\":[%s]" (validate_ports p) | None -> "");
    (match bootstrap with Some b -> Printf.sprintf "\"bootstrap\":\"%s\"" (escape_json b) | None -> "");
    (match network with Some n -> Printf.sprintf "\"network_mode\":\"%s\"" (escape_json n) | None -> "")
  ] in
  let json = "{" ^ String.concat "," fields ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/spawn" (validate_resource_id image_id)) json in
  extract_id response "service_id"

(** Clone an image *)
let image_clone ?public_key ?secret_key image_id ?name ?description () =
  let name_json = match name with Some n -> Printf.sprintf "\"name\":\"%s\"" (escape_json n) | None -> "" in
  let desc_json = match description with Some d -> Printf.sprintf "%s\"description\":\"%s\"" (if name_json <> "" then "," else "") (escape_json d) | None -> "" in
  let json = "{" ^ name_json ^ desc_json ^ "}" in
  let response = api_post ?public_key ?secret_key (Printf.sprintf "/images/%s/clone" (validate_resource_id image_id)) json in
  extract_json_value response "id"

(** Validate API keys *)
let validate_keys ?public_key ?secret_key () =
  api_post ?public_key ?secret_key "/keys/validate" ""

(* ============================================================================
   Library API - Platform Logs (paas logs, partner keys)
   Logs live on our portal, not our API host:
   GET {portal_base}/logs/<all|api|portal|pool/NODE>[/stream]?query.
   HMAC signs our path only ("ts:GET:path:"), never our query string.
   ============================================================================ *)

(** Minimal JSON value, enough to read our logs response *)
type json =
  | JNull
  | JBool of bool
  | JNum of string
  | JStr of string
  | JArr of json list
  | JObj of (string * json) list

exception Json_error

(** Parse a complete JSON document; raises [Json_error] on malformed input *)
let json_parse (s : string) : json =
  let n = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < n then s.[!pos] else '\000' in
  let rec ws () =
    if !pos < n && (match s.[!pos] with ' ' | '\t' | '\n' | '\r' -> true | _ -> false) then begin
      incr pos; ws ()
    end
  in
  let expect c = ws (); if peek () = c then incr pos else raise Json_error in
  let hex4 () =
    if !pos + 4 > n then raise Json_error;
    let v = int_of_string_opt ("0x" ^ String.sub s !pos 4) in
    pos := !pos + 4;
    match v with Some v -> v | None -> raise Json_error
  in
  let parse_string () =
    if peek () <> '"' then raise Json_error;
    incr pos;
    let buf = Buffer.create 64 in
    let rec loop () =
      if !pos >= n then raise Json_error;
      let c = s.[!pos] in
      incr pos;
      if c = '"' then ()
      else if c = '\\' then begin
        if !pos >= n then raise Json_error;
        let e = s.[!pos] in
        incr pos;
        (match e with
         | '"' -> Buffer.add_char buf '"'
         | '\\' -> Buffer.add_char buf '\\'
         | '/' -> Buffer.add_char buf '/'
         | 'b' -> Buffer.add_char buf '\b'
         | 'f' -> Buffer.add_char buf '\012'
         | 'n' -> Buffer.add_char buf '\n'
         | 'r' -> Buffer.add_char buf '\r'
         | 't' -> Buffer.add_char buf '\t'
         | 'u' ->
           let cp = hex4 () in
           let cp =
             if cp >= 0xD800 && cp <= 0xDBFF && !pos + 6 <= n
                && s.[!pos] = '\\' && s.[!pos + 1] = 'u' then begin
               pos := !pos + 2;
               let lo = hex4 () in
               if lo >= 0xDC00 && lo <= 0xDFFF
               then 0x10000 + ((cp - 0xD800) lsl 10) + (lo - 0xDC00)
               else 0xFFFD
             end
             else if cp >= 0xD800 && cp <= 0xDFFF then 0xFFFD
             else cp in
           Buffer.add_utf_8_uchar buf (Uchar.of_int cp)
         | _ -> raise Json_error);
        loop ()
      end else begin
        Buffer.add_char buf c;
        loop ()
      end
    in
    loop ();
    Buffer.contents buf
  in
  let literal word v =
    let l = String.length word in
    if !pos + l <= n && String.sub s !pos l = word then begin pos := !pos + l; v end
    else raise Json_error
  in
  let rec value () =
    ws ();
    match peek () with
    | '"' -> JStr (parse_string ())
    | '{' ->
      incr pos;
      ws ();
      if peek () = '}' then begin incr pos; JObj [] end
      else begin
        let rec members acc =
          ws ();
          let k = parse_string () in
          expect ':';
          let v = value () in
          ws ();
          match peek () with
          | ',' -> incr pos; members ((k, v) :: acc)
          | '}' -> incr pos; JObj (List.rev ((k, v) :: acc))
          | _ -> raise Json_error
        in
        members []
      end
    | '[' ->
      incr pos;
      ws ();
      if peek () = ']' then begin incr pos; JArr [] end
      else begin
        let rec elements acc =
          let v = value () in
          ws ();
          match peek () with
          | ',' -> incr pos; elements (v :: acc)
          | ']' -> incr pos; JArr (List.rev (v :: acc))
          | _ -> raise Json_error
        in
        elements []
      end
    | 't' -> literal "true" (JBool true)
    | 'f' -> literal "false" (JBool false)
    | 'n' -> literal "null" JNull
    | _ ->
      let start = !pos in
      while !pos < n && (match s.[!pos] with
          | '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true
          | _ -> false) do
        incr pos
      done;
      if !pos = start then raise Json_error;
      JNum (String.sub s start (!pos - start))
  in
  let v = value () in
  ws ();
  if !pos <> n then raise Json_error;
  v

(** Percent-encode a query value (RFC 3986 unreserved characters kept) *)
let url_encode s =
  let b = Buffer.create (String.length s * 3) in
  String.iter (fun c ->
    match c with
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' -> Buffer.add_char b c
    | _ -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c))) s;
  Buffer.contents b

(** Pool node names: [A-Za-z0-9._-]+, never "." or ".." *)
let valid_pool_node node =
  let re = Str.regexp "[A-Za-z0-9._-]+" in
  node <> "." && node <> ".."
  && Str.string_match re node 0 && Str.match_end () = String.length node

(** Logs path for [source] (all, api, portal, pool/NODE); "" means all.
    @raise Invalid_argument "Invalid log source: X" for anything else *)
let logs_path ?(stream=false) source =
  let src = if source = "" then "all" else source in
  let ok = match src with
    | "all" | "api" | "portal" -> true
    | _ ->
      String.length src > 5 && String.sub src 0 5 = "pool/"
      && valid_pool_node (String.sub src 5 (String.length src - 5)) in
  if not ok then invalid_arg ("Invalid log source: " ^ source);
  "/logs/" ^ src ^ (if stream then "/stream" else "")

(** "?k=v&..." from (key, value option) pairs; None / "" values are dropped *)
let logs_query params =
  let parts = List.filter_map (fun (k, v) ->
    match v with
    | Some v when v <> "" -> Some (k ^ "=" ^ url_encode v)
    | _ -> None) params in
  if parts = [] then "" else "?" ^ String.concat "&" parts

(** Signed GET to our portal (batch logs). Returns (status, body); status 0
    on a network failure. Like every curl_request call: 30s connect timeout,
    120s total, no redirects, raises [Api_error] on 402 / credit-403 / 429. *)
let portal_logs_get ?public_key ?secret_key path query =
  let (pk, sk) = get_credentials ?public_key ?secret_key () in
  let auth_headers = build_auth_headers pk sk "GET" path "" in
  curl_request ~config:auth_headers (Printf.sprintf " %s" (Filename.quote (portal_base ^ path ^ query)))

(**
   Fetch batch platform logs (partner keys with log access).

   @param source "all" (default), "api", "portal" or "pool/NODE"
   @param lines Number of lines, clamped to 1..10000 (default 100)
   @param since Time window like "5m" or an ISO timestamp (default "5m")
   @param grep Optional filter pattern
   @param level Optional minimum level (debug, info, notice, warning, err, crit)
   @return Raw JSON body: {"source","lines":[...]} or, for "all", lines of {"source","line"}
   @raise Invalid_argument on a bad source
   @raise Api_error on 402 / credit-403 / 429
   @raise Failure on any other non-200 status
*)
let logs_fetch ?public_key ?secret_key ?(source="all") ?(lines=100) ?(since="5m") ?grep ?level () =
  let lines = max 1 (min 10000 lines) in
  let path = logs_path source in
  let query = logs_query [
      ("lines", Some (string_of_int lines));
      ("since", Some since);
      ("grep", grep);
      ("level", level);
    ] in
  let (status, body) = portal_logs_get ?public_key ?secret_key path query in
  if status <> 200 then failwith (Printf.sprintf "HTTP %d: %s" status body);
  body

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

let curl_put_json _api_key endpoint json =
  let (public_key, secret_key) = get_api_keys () in
  api_put_json ~public_key ~secret_key endpoint json

let curl_put_text endpoint body =
  let (public_key, secret_key) = get_api_keys () in
  let auth_headers = build_auth_headers public_key secret_key "PUT" endpoint body in
  let (code, _) = curl_request ~config:auth_headers ~data:body
    (Printf.sprintf " -X PUT %s -H 'Content-Type: text/plain'" (Filename.quote (api_base ^ endpoint))) in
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
  curl_get api_key (Printf.sprintf "/services/%s/env" (cli_resource_id service_id))

let service_env_set service_id env_content =
  if String.length env_content > max_env_content_size then begin
    Printf.fprintf stderr "%sError: Env content exceeds maximum size of 64KB%s\n" red reset;
    false
  end else
    curl_put_text (Printf.sprintf "/services/%s/env" (cli_resource_id service_id)) env_content

let service_env_export service_id =
  let api_key = get_api_key () in
  let (public_key, secret_key) = get_api_keys () in
  let endpoint = Printf.sprintf "/services/%s/env/export" (cli_resource_id service_id) in
  let auth_headers = build_auth_headers public_key secret_key "POST" endpoint "{}" in
  let (_, response) = curl_request ~config:auth_headers ~data:"{}"
    (Printf.sprintf " -X POST %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  response

let service_env_delete service_id =
  let api_key = get_api_key () in
  try
    let _ = curl_delete api_key (Printf.sprintf "/services/%s/env" (cli_resource_id service_id)) in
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
       (match extract_json_value response "env" with
        | Some env -> Printf.printf "%s" (unescape_json env)
        | None ->
          (match extract_json_value response "content" with
           | Some content -> Printf.printf "%s" (unescape_json content)
           | None -> ()))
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

(* Strict browser URL check: http:// or https:// scheme, non-empty host,
   no whitespace / control characters anywhere in our url *)
let is_safe_browser_url url =
  let has_prefix p =
    String.length url >= String.length p
    && String.lowercase_ascii (String.sub url 0 (String.length p)) = p in
  let rest =
    if has_prefix "https://" then Some (String.sub url 8 (String.length url - 8))
    else if has_prefix "http://" then Some (String.sub url 7 (String.length url - 7))
    else None in
  let clean = ref true in
  String.iter (fun c -> let n = Char.code c in if n <= 0x20 || n >= 0x7f then clean := false) url;
  match rest with
  | None -> false
  | Some r ->
    let host_len =
      let i = ref 0 in
      while !i < String.length r && not (List.mem r.[!i] ['/'; '?'; '#']) do incr i done;
      !i in
    !clean && host_len > 0

(* Run one opener as a direct argv (never through a shell); true on exit 0 *)
let run_opener prog args =
  try
    let pid = Unix.create_process prog (Array.append [| prog |] args)
                Unix.stdin Unix.stdout Unix.stderr in
    match snd (Unix.waitpid [] pid) with
    | Unix.WEXITED 0 -> true
    | _ -> false
  with _ -> false

(* Open browser: validated url, argv-only launch (Windows: rundll32, never cmd /c start) *)
let open_browser url =
  if not (is_safe_browser_url url) then
    Printf.fprintf stderr "%sError: refusing to open unexpected URL%s\n%!" red reset
  else begin
    Printf.printf "%sOpening browser: %s%s\n%!" blue url reset;
    let ok = match Sys.os_type with
      | "Win32" -> run_opener "rundll32" [| "url.dll,FileProtocolHandler"; url |]
      | _ ->
        if Sys.file_exists "/System/Library/CoreServices" then run_opener "open" [| url |]
        else run_opener "xdg-open" [| url |]
    in
    if not ok then
      Printf.fprintf stderr "%sError: could not launch a browser%s\n%!" red reset
  end

(* Parse JSON response for stdout/stderr/exit_code: raw string body (decode
   with unescape_json) or integer text, at our top level or inside a nested
   "result" object. *)
let extract_field field json =
  match extract_result_value json field with
  | Some _ as v -> v
  | None ->
    (match extract_result_int json field with
     | Some i -> Some (string_of_int i)
     | None -> None)

(* Decode standard base64 (whitespace ignored, "=" padding optional);
   None on any other byte or a dangling 6-bit group. *)
let base64_decode (s : string) : string option =
  let value c = match c with
    | 'A' .. 'Z' -> Some (Char.code c - 65)
    | 'a' .. 'z' -> Some (Char.code c - 71)
    | '0' .. '9' -> Some (Char.code c + 4)
    | '+' -> Some 62
    | '/' -> Some 63
    | _ -> None in
  let buf = Buffer.create (String.length s * 3 / 4 + 3) in
  let acc = ref 0 and bits = ref 0 and count = ref 0 and padded = ref false in
  let ok = ref true in
  String.iter (fun c ->
      if !ok then
        match c with
        | ' ' | '\t' | '\r' | '\n' -> ()
        | '=' -> padded := true
        | _ when !padded -> ok := false
        | _ ->
          (match value c with
           | None -> ok := false
           | Some v ->
             incr count;
             acc := ((!acc lsl 6) lor v) land 0xFFFFFF;
             bits := !bits + 6;
             if !bits >= 8 then begin
               bits := !bits - 8;
               Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xFF))
             end))
    s;
  if !ok && !count mod 4 <> 1 then Some (Buffer.contents buf) else None

(* Strict basename for a server-supplied artifact filename: non-empty,
   <= 255 bytes, not "." / "..", no leading "-", no "/" "\\" NUL or other
   control bytes / DEL. *)
let is_safe_artifact_filename name =
  let n = String.length name in
  let bad = ref false in
  String.iter (fun c ->
      if c = '/' || c = '\\' || Char.code c < 0x20 || Char.code c = 0x7f then bad := true)
    name;
  n > 0 && n <= 255 && name <> "." && name <> ".." && name.[0] <> '-' && not !bad

(* Save execute-response artifacts into out_dir (default ".", created 0700).
   Each file is written 0600 via write_private_file: symlinked targets are
   refused and content lands in an O_EXCL temp renamed into place.
   Returns our count of artifacts that were not saved. *)
let save_artifacts response out_dir =
  let artifacts =
    match (try json_parse response with Json_error -> JNull) with
    | JObj fields ->
      (match List.assoc_opt "artifacts" fields with
       | Some (JArr l) -> l
       | _ ->
         (* GET /jobs may nest artifacts under "result" *)
         (match List.assoc_opt "result" fields with
          | Some (JObj rf) ->
            (match List.assoc_opt "artifacts" rf with Some (JArr l) -> l | _ -> [])
          | _ -> []))
    | _ -> [] in
  if artifacts = [] then 0
  else begin
    let dir = match out_dir with Some d when d <> "" -> d | _ -> "." in
    let dir_ok =
      match Unix.stat dir with
      | { Unix.st_kind = Unix.S_DIR; _ } -> true
      | _ ->
        Printf.fprintf stderr "%sError: artifact output path is not a directory: %s%s\n" red dir reset;
        false
      | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
        (try Unix.mkdir dir 0o700; true
         with Unix.Unix_error (e, _, _) ->
           Printf.fprintf stderr "%sError: cannot create artifact directory %s: %s%s\n"
             red dir (Unix.error_message e) reset;
           false)
      | exception Unix.Unix_error (e, _, _) ->
        Printf.fprintf stderr "%sError: cannot access artifact directory %s: %s%s\n"
          red dir (Unix.error_message e) reset;
        false in
    if not dir_ok then List.length artifacts
    else
      List.fold_left (fun failures art ->
          let field k = match art with
            | JObj f -> (match List.assoc_opt k f with Some (JStr v) -> Some v | _ -> None)
            | _ -> None in
          match field "filename" with
          | Some name when is_safe_artifact_filename name ->
            let encoded = match field "content_base64" with
              | Some e -> Some e
              | None -> field "content" in
            (match encoded with
             | None ->
               Printf.fprintf stderr "Warning: skipping artifact %S with no content\n" name;
               failures + 1
             | Some e ->
               match base64_decode e with
               | None ->
                 Printf.fprintf stderr "Warning: skipping artifact %S: invalid base64\n" name;
                 failures + 1
               | Some data ->
                 let target = Filename.concat dir name in
                 (try
                    write_private_file ~mode:0o600 target data;
                    Printf.fprintf stderr "Saved: %s\n" target;
                    failures
                  with Sys_error msg | Failure msg ->
                    Printf.fprintf stderr "%sError: could not write artifact %s: %s%s\n"
                      red target msg reset;
                    failures + 1
                     | Unix.Unix_error (err, _, _) ->
                    Printf.fprintf stderr "%sError: could not write artifact %s: %s%s\n"
                      red target (Unix.error_message err) reset;
                    failures + 1))
          | other ->
            Printf.fprintf stderr "Warning: skipping artifact with unsafe filename %S\n"
              (Option.value ~default:"<missing>" other);
            failures + 1)
        0 artifacts
  end

(* Execute command *)
let execute_command file env_vars input_files artifacts out_dir network vcpu =
  let api_key = get_api_key () in
  let ext = get_extension file in
  let language = match file_to_lang file with
    | Some lang -> lang
    | None ->
      Printf.fprintf stderr "Error: Unknown extension: %s\n" ext;
      exit 1
  in
  let code = read_file file in
  let env_json = if env_vars = [] then ""
    else ",\"env\":{" ^ (String.concat "," (List.map (fun (k, v) ->
      Printf.sprintf "\"%s\":\"%s\"" (escape_json k) (escape_json v)) env_vars)) ^ "}"
  in
  let input_files_json = build_input_files_json_specs input_files in
  (* -o DIR implies -a: an output directory only makes sense with artifacts *)
  let artifacts = artifacts || out_dir <> None in
  let artifacts_json = if artifacts then ",\"return_artifact\":true" else "" in
  let network_json = match network with Some n -> Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json n) | None -> "" in
  let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
  let json = Printf.sprintf "{\"language\":\"%s\",\"code\":\"%s\"%s%s%s%s%s%s}"
    (escape_json language) (escape_json code) env_json input_files_json artifacts_json network_json vcpu_json (os_json !cli_os) in

  let (public_key, secret_key) = get_api_keys () in
  let auth_headers = build_auth_headers public_key secret_key "POST" "/execute" json in
  let (status, response) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X POST %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ "/execute"))) in
  check_clock_drift response;
  check_http_status status response;

  (* POST /execute may answer 202 {"job_id", "status": "pending"}; poll
     GET /jobs/:job_id until a terminal status before reading output. *)
  let terminal_states = ["completed"; "failed"; "timeout"; "cancelled"] in
  let response =
    match (if status = 202 || extract_field "stdout" response = None
           then extract_json_value response "job_id" else None) with
    | None -> response
    | Some job_id ->
      let path = Printf.sprintf "/jobs/%s" (validate_resource_id job_id) in
      let max_polls = 900 in
      let rec poll i =
        if i >= max_polls then begin
          Printf.fprintf stderr "%sError: job %s did not finish after %d polls%s\n"
            red job_id max_polls reset;
          exit 1
        end else begin
          Unix.sleepf (float_of_int poll_delays.(min i (Array.length poll_delays - 1)) /. 1000.0);
          let job = api_get path in
          match extract_json_value job "status" with
          | Some st when List.mem st terminal_states -> job
          | _ -> poll (i + 1)
        end
      in
      poll 0
  in
  let job_status = extract_json_value response "status" in

  (* Parse response *)
  (match extract_field "stdout" response with
   | Some s -> Printf.printf "%s%s%s" blue (unescape_json s) reset
   | None -> ());
  (match extract_field "stderr" response with
   | Some s -> Printf.fprintf stderr "%s%s%s" red (unescape_json s) reset
   | None -> ());
  let exit_code = match extract_field "exit_code" response with
    | Some s -> Option.value ~default:0 (int_of_string_opt (String.trim s))
    | None -> 0
  in
  (* failed / timeout / cancelled is never a success, whatever exit_code says *)
  let exit_code = match job_status with
    | Some st when exit_code = 0 && List.mem st ["failed"; "timeout"; "cancelled"] -> 1
    | _ -> exit_code
  in
  let artifact_failures = if artifacts then save_artifacts response out_dir else 0 in
  flush stdout;
  if exit_code <> 0 then begin
    let final_code = if exit_code > 0 && exit_code < 256 then exit_code else 1 in
    exit final_code
  end;
  exit (if artifact_failures > 0 then 1 else 0)

(* Drop CR, LF and every other control byte (< 0x20, 0x7f) so a header value
   written to a -H @file can never add extra headers. *)
let clean_header_value v =
  String.concat "" (List.map (String.make 1)
    (List.filter (fun c -> Char.code c >= 0x20 && Char.code c <> 0x7f)
       (List.init (String.length v) (String.get v))))

(** POST /keys/validate, empty body, signed; returns (http_code, body).
    Headers travel in a 0600 temp file. *)
let key_validate_post public_key secret_key =
  let endpoint = "/keys/validate" in
  let timestamp = string_of_int (int_of_float (Unix.time ())) in
  let signature = make_signature secret_key timestamp "POST" endpoint "" in
  let headers =
    Printf.sprintf "Authorization: Bearer %s\nX-Timestamp: %s\nX-Signature: %s\nContent-Type: application/json\n"
      (clean_header_value public_key) timestamp signature in
  let hdr_file = Filename.temp_file "un_ocaml_hdr" ".txt" in
  let oc = open_out_gen [Open_wronly; Open_creat; Open_trunc; Open_binary] 0o600 hdr_file in
  Unix.chmod hdr_file 0o600;
  output_string oc headers;
  close_out oc;
  let resp_hdr_file = write_private_temp "un_ocaml_resp" ".hdr" "" in
  let cmd = Printf.sprintf "curl -s --connect-timeout 30 --max-time 120 -D %s -w '\\n%%{http_code}' -X POST %s -H @%s"
      (Filename.quote resp_hdr_file) (Filename.quote (api_base ^ endpoint)) (Filename.quote hdr_file) in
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
    let url = Printf.sprintf "%s/buy-credit?key=%s" portal_base (percent_encode public_key) in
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
      else (try
              let n = int_of_string (String.trim (Sys.getenv "UNSANDBOX_ACCOUNT")) in
              if n >= 0 then n else 0
            with Not_found | Failure _ -> 0) in
    let home_csvs = match get_home_dir () with
      | Some home -> [Filename.concat home ".unsandbox/accounts.csv"]
      | None -> [] in
    List.find_opt (fun p -> load_csv_at p index <> None) (home_csvs @ ["accounts.csv"])
  end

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
    (* write_private_file: 0600 random temp in our same directory + rename *)
    write_private_file path (String.concat "\n" lines);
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
      (clean_header_value public_key) timestamp signature
    ^ (match sudo with
       | Some (otp, challenge) ->
         Printf.sprintf "X-Sudo-OTP: %s\nX-Sudo-Challenge: %s\n"
           (clean_header_value otp) (clean_header_value challenge)
       | None -> "") in
  let hdr_file = Filename.temp_file "un_ocaml_hdr" ".txt" in
  let body_file = Filename.temp_file "un_ocaml_body" ".json" in
  write_private_file hdr_file headers;
  write_private_file body_file body;
  let resp_hdr_file = write_private_temp "un_ocaml_resp" ".hdr" "" in
  let cmd = Printf.sprintf "curl -s --connect-timeout 30 --max-time 120 -D %s -w '\\n%%{http_code}' -X POST %s -H @%s --data-binary @%s"
      (Filename.quote resp_hdr_file) (Filename.quote (api_base ^ endpoint)) (Filename.quote hdr_file) (Filename.quote body_file) in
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
  let home = match get_home_dir () with
    | Some h -> h
    | None ->
      prerr_endline "Error: HOME is not set; cannot store our rotation challenge in ~/.unsandbox";
      exit 2 in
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
let session_command ?(multiplexer=None) action shell network vcpu input_files =
  let api_key = get_api_key () in
  match action with
  | "list" ->
    let response = curl_get api_key "/sessions" in
    Printf.printf "%s\n" response
  | "kill" ->
    (match shell with
     | Some sid ->
       let _ = curl_delete api_key ("/sessions/" ^ cli_resource_id sid) in
       Printf.printf "%sSession terminated: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --kill requires session ID\n";
       exit 1)
  | "freeze" ->
    (match shell with
     | Some sid ->
       let _ = curl_post api_key ("/sessions/" ^ cli_resource_id sid ^ "/freeze") "{}" in
       Printf.printf "%sSession frozen: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --freeze requires session ID\n";
       exit 1)
  | "unfreeze" ->
    (match shell with
     | Some sid ->
       let _ = curl_post api_key ("/sessions/" ^ cli_resource_id sid ^ "/unfreeze") "{}" in
       Printf.printf "%sSession unfreezing: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --unfreeze requires session ID\n";
       exit 1)
  | "boost" ->
    (match shell with
     | Some sid ->
       let v = match vcpu with Some n -> n | None -> 2 in
       if v < 1 || v > 8 then begin
         Printf.fprintf stderr "%sError: --vcpu must be between 1 and 8%s\n" red reset;
         exit 1
       end;
       let json = Printf.sprintf "{\"vcpu\":%d}" v in
       let _ = curl_post api_key ("/sessions/" ^ cli_resource_id sid ^ "/boost") json in
       Printf.printf "%sSession boosted to %d vCPU: %s%s\n" green v sid reset
     | None ->
       Printf.fprintf stderr "Error: --boost requires session ID\n";
       exit 1)
  | "unboost" ->
    (match shell with
     | Some sid ->
       let _ = curl_post api_key ("/sessions/" ^ cli_resource_id sid ^ "/unboost") "{}" in
       Printf.printf "%sSession unboosted: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --unboost requires session ID\n";
       exit 1)
  | "create" ->
    let sh = match shell with Some s -> s | None -> "bash" in
    let network_json = match network with Some n -> Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json n) | None -> "" in
    let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
    let multiplexer_json = match multiplexer with
      | Some m when String.length m > 0 -> Printf.sprintf ",\"multiplexer\":\"%s\"" (escape_json m)
      | _ -> ""
    in
    let input_files_json = build_input_files_json_specs input_files in
    let json = Printf.sprintf "{\"shell\":\"%s\"%s%s%s%s%s}" (escape_json sh) network_json vcpu_json multiplexer_json input_files_json (os_json !cli_os) in
    let response = curl_post api_key "/sessions" json in
    Printf.printf "%sSession created (WebSocket required)%s\n" yellow reset;
    Printf.printf "%s\n" response
  | _ -> ()

(* Set unfreeze_on_demand for a service *)
let set_service_unfreeze_on_demand service_id enabled =
  let (public_key, secret_key) = get_api_keys () in
  let enabled_str = if enabled then "true" else "false" in
  let json = Printf.sprintf "{\"unfreeze_on_demand\":%s}" enabled_str in
  let endpoint = Printf.sprintf "/services/%s" (cli_resource_id service_id) in
  let auth_headers = build_auth_headers public_key secret_key "PATCH" endpoint json in
  let (_, body) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PATCH %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  print_string body;
  true

(* Set show_freeze_page for a service *)
let set_service_show_freeze_page service_id enabled =
  let (public_key, secret_key) = get_api_keys () in
  let enabled_str = if enabled then "true" else "false" in
  let json = Printf.sprintf "{\"show_freeze_page\":%s}" enabled_str in
  let endpoint = Printf.sprintf "/services/%s" (cli_resource_id service_id) in
  let auth_headers = build_auth_headers public_key secret_key "PATCH" endpoint json in
  let (_, body) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PATCH %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  print_string body;
  true

(* Update custom domains for a service via PUT /services/:id/domains *)
let set_service_domains service_id wire_key domains_raw =
  let valid_id = cli_resource_id service_id in
  let ds = List.filter (fun x -> x <> "")
      (List.map String.trim (String.split_on_char ',' domains_raw)) in
  if (wire_key = "add" || wire_key = "remove") && ds = [] then begin
    Printf.fprintf stderr "%sError: --domains must contain at least one domain%s\n" red reset;
    exit 1
  end;
  let (public_key, secret_key) = get_api_keys () in
  let items = String.concat "," (List.map (fun x -> Printf.sprintf "\"%s\"" (escape_json x)) ds) in
  let json = Printf.sprintf "{\"%s\":[%s]}" wire_key items in
  let endpoint = Printf.sprintf "/services/%s/domains" valid_id in
  let auth_headers = build_auth_headers public_key secret_key "PUT" endpoint json in
  let (_, body) = curl_request ~config:auth_headers ~data:json
    (Printf.sprintf " -X PUT %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
  Printf.printf "%s\n" body

let cli_service_fork sid name ports vcpu network no_start as_json =
  let safe_sid = cli_resource_id sid in
  let parts = ref [] in
  (match name with
   | Some n when n <> "" ->
     parts := Printf.sprintf "\"name\":\"%s\"" (escape_json n) :: !parts
   | _ -> ());
  (match ports with
   | Some p ->
     parts := Printf.sprintf "\"ports\":[%s]" (cli_ports p) :: !parts
   | None -> ());
  (match vcpu with
   | Some v ->
     if v < 1 || v > 8 then begin
       Printf.fprintf stderr "%sError: invalid --vcpu '%d' (expected integer 1-8)%s\n" red v reset;
       exit 1
     end;
     parts := Printf.sprintf "\"vcpu\":%d" v :: !parts
   | None -> ());
  (match network with
   | Some net when net <> "" ->
     if net <> "zerotrust" && net <> "semitrusted" then begin
       Printf.fprintf stderr "%sError: invalid --network '%s' (expected zerotrust or semitrusted)%s\n" red net reset;
       exit 1
     end;
     parts := Printf.sprintf "\"network_mode\":\"%s\"" net :: !parts
   | _ -> ());
  if no_start then
    parts := "\"start\":false" :: !parts;
  let json = "{" ^ String.concat "," (List.rev !parts) ^ "}" in
  let api_key = get_api_key () in
  let response = curl_post api_key ("/services/" ^ safe_sid ^ "/fork") json in
  if as_json then
    Printf.printf "%s\n" response
  else begin
    let new_id = match extract_json_value response "id" with
      | Some v -> unescape_json v
      | None -> (match extract_json_value response "service_id" with Some v -> unescape_json v | None -> "")
    in
    Printf.printf "%sService forked: %s%s\n" green new_id reset;
    (match extract_json_value response "name" with Some v -> Printf.printf "Name: %s\n" (unescape_json v) | None -> ());
    (match extract_json_value response "forked_from" with Some v -> Printf.printf "Forked from: %s\n" (unescape_json v) | None -> ());
    (match extract_json_value response "url" with Some v -> Printf.printf "URL: %s\n" (unescape_json v) | None -> ());
    (match extract_json_value response "status" with Some v -> Printf.printf "Status: %s\n" (unescape_json v) | None -> ())
  end

let parse_max_unattended_cli v =
  let len = String.length v in
  let all_digits = len > 0 && (
    let ok = ref true in
    for i = 0 to len - 1 do
      if v.[i] < '0' || v.[i] > '9' then ok := false
    done;
    !ok
  ) in
  let n = if all_digits then (try int_of_string v with _ -> -1) else -1 in
  if n < 1 || n > 100 then begin
    Printf.fprintf stderr "%sError: --max-unattended requires an integer 1-100, got: %s%s\n" red v reset;
    exit 1
  end;
  n

let cli_service_cron mode sid sched cmd max_unattended as_json =
  let safe_sid = cli_resource_id sid in
  let endpoint = "/services/" ^ safe_sid ^ "/cron" in
  match mode with
  | "get" ->
    let api_key = get_api_key () in
    let response = curl_get api_key endpoint in
    if as_json then Printf.printf "%s\n" response
    else begin
      if Str.string_match (Str.regexp ".*\"entries\"[ \t]*:[ \t]*\\[\\]") response 0 then
        Printf.printf "No cron entries configured for service: %s\n" sid
      else
        Printf.printf "%s\n" response
    end
  | "set" ->
    let s = match sched with Some x -> x | None -> "" in
    let c = match cmd with Some x -> x | None -> "" in
    if String.trim s = "" then begin
      Printf.fprintf stderr "%sError: --cron-set schedule must not be empty%s\n" red reset;
      exit 1
    end;
    if String.trim c = "" then begin
      Printf.fprintf stderr "%sError: --cron-set command must not be empty%s\n" red reset;
      exit 1
    end;
    let max_part = match max_unattended with
      | Some n -> Printf.sprintf ",\"max_unattended\":%d" n
      | None -> ""
    in
    let json = Printf.sprintf "{\"entries\":[{\"schedule\":\"%s\",\"command\":\"%s\"}]%s}"
      (escape_json s) (escape_json c) max_part in
    let api_key = get_api_key () in
    let response = curl_put_json api_key endpoint json in
    if as_json then Printf.printf "%s\n" response
    else Printf.printf "%sCron schedule updated: %s%s\n" green sid reset
  | "sync" ->
    let max_part = match max_unattended with
      | Some n -> Printf.sprintf ",\"max_unattended\":%d" n
      | None -> ""
    in
    let json = Printf.sprintf "{\"sync_crontab\":true%s}" max_part in
    let api_key = get_api_key () in
    let response = curl_put_json api_key endpoint json in
    if as_json then Printf.printf "%s\n" response
    else Printf.printf "%sCrontab synced: %s%s\n" green sid reset
  | "clear" ->
    let api_key = get_api_key () in
    let response = curl_delete api_key endpoint in
    if as_json then Printf.printf "%s\n" response
    else Printf.printf "%sCron schedule cleared: %s%s\n" green sid reset
  | _ ->
    Printf.fprintf stderr "%sError: unknown cron mode%s\n" red reset;
    exit 1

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
       let response = curl_get api_key ("/services/" ^ cli_resource_id sid) in
       Printf.printf "%s\n" response
     | None ->
       Printf.fprintf stderr "Error: --info requires service ID\n";
       exit 1)
  | "logs" ->
    (match name with
     | Some sid ->
       let response = curl_get api_key ("/services/" ^ cli_resource_id sid ^ "/logs?all=true") in
       Printf.printf "%s\n" response
     | None ->
       Printf.fprintf stderr "Error: --logs requires service ID\n";
       exit 1)
  | "tail" ->
    (match name with
     | Some sid ->
       let response = curl_get api_key ("/services/" ^ cli_resource_id sid ^ "/logs") in
       Printf.printf "%s\n" response
     | None ->
       Printf.fprintf stderr "Error: --tail requires service ID\n";
       exit 1)
  | "sleep" ->
    (match name with
     | Some sid ->
       let _ = curl_post api_key ("/services/" ^ cli_resource_id sid ^ "/freeze") "{}" in
       Printf.printf "%sService frozen: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --freeze requires service ID\n";
       exit 1)
  | "wake" ->
    (match name with
     | Some sid ->
       let _ = curl_post api_key ("/services/" ^ cli_resource_id sid ^ "/unfreeze") "{}" in
       Printf.printf "%sService unfreezing: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --unfreeze requires service ID\n";
       exit 1)
  | "lock" ->
    (match name with
     | Some sid ->
       let _ = curl_post api_key ("/services/" ^ cli_resource_id sid ^ "/lock") "{}" in
       Printf.printf "%sService locked: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --lock requires service ID\n";
       exit 1)
  | "unlock" ->
    (match name with
     | Some sid ->
       (match api_post_with_sudo ("/services/" ^ cli_resource_id sid ^ "/unlock") "{}" with
        | SudoSuccess _ -> Printf.printf "%sService unlocked: %s%s\n" green sid reset
        | SudoCancelled -> exit 1
        | SudoError msg ->
          Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
          exit 1)
     | None ->
       Printf.fprintf stderr "Error: --unlock requires service ID\n";
       exit 1)
  | "destroy" ->
    (match name with
     | Some sid ->
       (match api_delete_with_sudo ("/services/" ^ cli_resource_id sid) with
        | SudoSuccess _ -> Printf.printf "%sService destroyed: %s%s\n" green sid reset
        | SudoCancelled -> exit 1
        | SudoError msg ->
          Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
          exit 1)
     | None ->
       Printf.fprintf stderr "Error: --destroy requires service ID\n";
       exit 1)
  | "redeploy" ->
    (match name with
     | Some sid ->
       let parts = [] in
       let parts = match bootstrap with
         | Some b -> Printf.sprintf "\"bootstrap\":\"%s\"" (escape_json b) :: parts
         | None -> parts
       in
       let parts = match bootstrap_file with
         | Some f ->
           if not (Sys.file_exists f) then begin
             Printf.fprintf stderr "%sError: Bootstrap file not found: %s%s\n" red f reset;
             exit 1
           end;
           let content = read_file f in
           Printf.sprintf "\"bootstrap_content\":\"%s\"" (escape_json content) :: parts
         | None -> parts
       in
       let input_files_json = build_input_files_json_specs input_files in
       let parts =
         if String.length input_files_json > 1 then
           String.sub input_files_json 1 (String.length input_files_json - 1) :: parts
         else parts
       in
       let json = "{" ^ String.concat "," (List.rev parts) ^ "}" in
       let _ = curl_post api_key ("/services/" ^ cli_resource_id sid ^ "/redeploy") json in
       Printf.printf "%sService redeploying: %s%s\n" green sid reset
     | None ->
       Printf.fprintf stderr "Error: --redeploy requires service ID\n";
       exit 1)
  | "resize" ->
    (match (name, vcpu) with
     | (Some sid, Some v) ->
       if v < 1 || v > 8 then begin
         Printf.fprintf stderr "%sError: vCPU must be between 1 and 8%s\n" red reset;
         exit 1
       end;
       let json = Printf.sprintf "{\"vcpu\":%d}" v in
       let endpoint = Printf.sprintf "/services/%s" (cli_resource_id sid) in
       let (public_key, secret_key) = get_api_keys () in
       let auth_headers = build_auth_headers public_key secret_key "PATCH" endpoint json in
       let (_, body) = curl_request ~config:auth_headers ~data:json
         (Printf.sprintf " -X PATCH %s -H 'Content-Type: application/json'" (Filename.quote (api_base ^ endpoint))) in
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
       let enabled = match String.lowercase_ascii enabled_str with
         | "true" | "1" -> true
         | "false" | "0" -> false
         | _ ->
           Printf.fprintf stderr "%sError: --set-unfreeze-on-demand requires true or false, got: %s%s\n" red enabled_str reset;
           exit 1
       in
       let _ = set_service_unfreeze_on_demand sid enabled in
       let status = if enabled then "enabled" else "disabled" in
       Printf.printf "%sUnfreeze-on-demand %s for service: %s%s\n" green status sid reset
     | _ ->
       Printf.fprintf stderr "%sError: --set-unfreeze-on-demand requires <service_id> <true|false>%s\n" red reset;
       exit 1)
  | ("show_freeze_page" | "no_show_freeze_page") as sfp_act ->
    let enabled = (sfp_act = "show_freeze_page") in
    let flag = if enabled then "--show-freeze-page" else "--no-show-freeze-page" in
    (match name with
     | Some sid ->
       let _ = set_service_show_freeze_page sid enabled in
       Printf.printf "%sService show_freeze_page set to %s: %s%s\n" green (if enabled then "true" else "false") sid reset
     | None ->
       Printf.fprintf stderr "%sError: %s requires a service ID%s\n" red flag reset;
       exit 1)
  | ("auto_unfreeze" | "no_auto_unfreeze") as au_act ->
    let enabled = (au_act = "auto_unfreeze") in
    let flag = if enabled then "--auto-unfreeze" else "--no-auto-unfreeze" in
    (match name with
     | Some sid ->
       let _ = set_service_unfreeze_on_demand sid enabled in
       Printf.printf "%sService unfreeze_on_demand set to %s: %s%s\n" green (if enabled then "true" else "false") sid reset
     | None ->
       Printf.fprintf stderr "%sError: %s requires a service ID%s\n" red flag reset;
       exit 1)
  | ("add_domain" | "remove_domain" | "set_domains") as dom_act ->
    let (flag, wire_key) = match dom_act with
      | "add_domain" -> ("--add-domain", "add")
      | "remove_domain" -> ("--remove-domain", "remove")
      | _ -> ("--set-domains", "custom_domains")
    in
    (match (name, !cli_service_domains) with
     | (Some sid, Some raw) -> set_service_domains sid wire_key raw
     | (None, _) ->
       Printf.fprintf stderr "%sError: %s requires a service ID%s\n" red flag reset;
       exit 1
     | (_, None) ->
       Printf.fprintf stderr "%sError: --domains required with %s%s\n" red flag reset;
       exit 1)
  | "execute" ->
    (match name with
     | Some sid ->
       (match bootstrap with
        | Some cmd ->
          let json = Printf.sprintf "{\"command\":\"%s\"}" (escape_json cmd) in
          let response = curl_post api_key ("/services/" ^ cli_resource_id sid ^ "/execute") json in
          let result = cli_service_execute_result response in
          if result.stdout <> "" then Printf.printf "%s%s%s" blue result.stdout reset;
          if result.stderr <> "" then Printf.fprintf stderr "%s%s%s" red result.stderr reset;
          if result.exit_code <> 0 then begin
            flush stdout;
            exit (if result.exit_code > 0 && result.exit_code < 256 then result.exit_code else 1)
          end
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
       let response = curl_post api_key ("/services/" ^ cli_resource_id sid ^ "/execute") json in
       (match (cli_service_execute_result response).stdout with
        | "" ->
          Printf.fprintf stderr "%sError: Failed to fetch bootstrap (service not running or no bootstrap file)%s\n" red reset;
          exit 1
        | script ->
          let dump_target = match bootstrap_file with Some _ as f -> f | None -> service_type in
          (match dump_target with
           | Some file ->
             (try write_private_file ~mode:0o700 file script
              with Sys_error msg | Failure msg ->
                Printf.fprintf stderr "%sError: cannot write %s: %s%s\n" red file msg reset;
                exit 1
                 | Unix.Unix_error (e, _, _) ->
                Printf.fprintf stderr "%sError: cannot write %s: %s%s\n" red file (Unix.error_message e) reset;
                exit 1);
             Printf.printf "Bootstrap saved to %s\n" file
           | None ->
             Printf.printf "%s" script))
     | None ->
       Printf.fprintf stderr "Error: --dump-bootstrap requires service ID\n";
       exit 1)
  | "create" ->
    (match name with
     | Some n ->
       let ports_json = match ports with Some p -> Printf.sprintf ",\"ports\":[%s]" (cli_ports p) | None -> "" in
       let bootstrap_json = match bootstrap with Some b -> Printf.sprintf ",\"bootstrap\":\"%s\"" (escape_json b) | None -> "" in
       let bootstrap_content_json = match bootstrap_file with
         | Some f ->
           let content = read_file f in
           Printf.sprintf ",\"bootstrap_content\":\"%s\"" (escape_json content)
         | None -> ""
       in
       let service_type_json = match service_type with Some t -> Printf.sprintf ",\"service_type\":\"%s\"" (escape_json t) | None -> "" in
       let network_json = match network with Some net -> Printf.sprintf ",\"network_mode\":\"%s\"" (escape_json net) | None -> "" in
       let vcpu_json = match vcpu with Some v -> Printf.sprintf ",\"vcpu\":%d" v | None -> "" in
       let unfreeze_on_demand_json = if unfreeze_on_demand then ",\"unfreeze_on_demand\":true" else "" in
       let input_files_json = build_input_files_json_specs input_files in
       let domains_json = match !cli_service_domains with
         | Some d ->
           let ds = List.filter (fun x -> x <> "")
               (List.map String.trim (String.split_on_char ',' d)) in
           if ds = [] then ""
           else Printf.sprintf ",\"custom_domains\":[%s]"
               (String.concat "," (List.map (fun x -> Printf.sprintf "\"%s\"" (escape_json x)) ds))
         | None -> "" in
       let json = Printf.sprintf "{\"name\":\"%s\"%s%s%s%s%s%s%s%s%s%s}" (escape_json n) ports_json bootstrap_json bootstrap_content_json service_type_json network_json vcpu_json unfreeze_on_demand_json input_files_json domains_json (os_json !cli_os) in
       let response = curl_post api_key "/services" json in
       Printf.printf "%sService created%s\n" green reset;
       Printf.printf "%s\n" response;
       (* Auto-set vault if env vars were provided *)
       (match extract_id response "service_id" with
        | None when envs <> [] || env_file <> None ->
          Printf.fprintf stderr "%sError: no service id in response; vault not set%s\n" red reset;
          exit 1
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

(* Parse -f/--file and -F/--file-path flags from argument list *)
let rec parse_input_files acc = function
  | [] -> List.rev acc
  | ("-f" | "--file") :: file :: rest ->
    if Sys.file_exists file then
      parse_input_files ((file, false) :: acc) rest
    else begin
      Printf.fprintf stderr "Error: File not found: %s\n" file;
      exit 1
    end
  | (("-f" | "--file") as flag) :: [] ->
    Printf.fprintf stderr "Error: %s requires a value\n" flag;
    exit 1
  | ("-F" | "--file-path") :: file :: rest ->
    if Sys.file_exists file then
      parse_input_files ((file, true) :: acc) rest
    else begin
      Printf.fprintf stderr "Error: File not found: %s\n" file;
      exit 1
    end
  | (("-F" | "--file-path") as flag) :: [] ->
    Printf.fprintf stderr "Error: %s requires a value\n" flag;
    exit 1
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
  let list_filter = ref "" in
  let description = ref "" in
  let grant = ref None in
  let revoke = ref None in
  let trusted_id = ref "" in
  let transfer = ref None in
  let usage_error msg =
    Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
    exit 1
  in
  let fail_on_error response =
    let has_error =
      try ignore (Str.search_forward (Str.regexp "\"error\"[ \t\r\n]*:") response 0); true
      with Not_found -> false in
    if has_error then begin
      Printf.fprintf stderr "%sError: %s%s\n" red response reset;
      exit 1
    end
  in
  let rec parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports = function
    | [] ->
      if list_mode then begin
        let endpoint = if !list_filter = "" then "/images" else "/images/" ^ !list_filter in
        let response = curl_get api_key endpoint in
        Printf.printf "%s\n" response
      end
      else if info_id <> "" then begin
        let response = curl_get api_key (Printf.sprintf "/images/%s" (cli_resource_id info_id)) in
        Printf.printf "%s\n" response
      end
      else if delete_id <> "" then begin
        (match api_delete_with_sudo (Printf.sprintf "/images/%s" (cli_resource_id delete_id)) with
         | SudoSuccess _ -> Printf.printf "%sImage deleted: %s%s\n" green delete_id reset
         | SudoCancelled -> exit 1
         | SudoError msg ->
           Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
           exit 1)
      end
      else if lock_id <> "" then begin
        let _ = curl_post api_key (Printf.sprintf "/images/%s/lock" (cli_resource_id lock_id)) "{}" in
        Printf.printf "%sImage locked: %s%s\n" green lock_id reset
      end
      else if unlock_id <> "" then begin
        (match api_post_with_sudo (Printf.sprintf "/images/%s/unlock" (cli_resource_id unlock_id)) "{}" with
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
        let name_json = if name <> "" then Printf.sprintf ",\"name\":\"%s\"" (escape_json name) else "" in
        let desc_json = if !description <> "" then Printf.sprintf ",\"description\":\"%s\"" (escape_json !description) else "" in
        let json = Printf.sprintf "{\"source_type\":\"%s\",\"source_id\":\"%s\"%s%s}" (escape_json source_type) (escape_json publish_id) name_json desc_json in
        let response = curl_post api_key "/images" json in
        Printf.printf "%sImage published%s\n" green reset;
        Printf.printf "%s\n" response
      end
      else if visibility_id <> "" && visibility_mode <> "" then begin
        let json = Printf.sprintf "{\"visibility\":\"%s\"}" (escape_json visibility_mode) in
        let _ = curl_post api_key (Printf.sprintf "/images/%s/visibility" (cli_resource_id visibility_id)) json in
        Printf.printf "%sImage visibility set to %s: %s%s\n" green visibility_mode visibility_id reset
      end
      else if spawn_id <> "" then begin
        let name_json = if name <> "" then Printf.sprintf "\"name\":\"%s\"" (escape_json name) else "" in
        let ports_json = if ports <> "" then Printf.sprintf "%s\"ports\":[%s]" (if name <> "" then "," else "") (cli_ports ports) else "" in
        let json = Printf.sprintf "{%s%s}" name_json ports_json in
        let response = curl_post api_key (Printf.sprintf "/images/%s/spawn" (cli_resource_id spawn_id)) json in
        Printf.printf "%sService spawned from image%s\n" green reset;
        Printf.printf "%s\n" response
      end
      else if clone_id <> "" then begin
        let fields =
          (if name <> "" then [Printf.sprintf "\"name\":\"%s\"" (escape_json name)] else [])
          @ (if !description <> "" then [Printf.sprintf "\"description\":\"%s\"" (escape_json !description)] else []) in
        let json = "{" ^ String.concat "," fields ^ "}" in
        let response = curl_post api_key (Printf.sprintf "/images/%s/clone" (cli_resource_id clone_id)) json in
        Printf.printf "%sImage cloned%s\n" green reset;
        Printf.printf "%s\n" response
      end
      else if !grant <> None then begin
        let (gid, key) = Option.get !grant in
        let json = Printf.sprintf "{\"api_key\":\"%s\"}" (escape_json key) in
        let response = curl_post api_key (Printf.sprintf "/images/%s/grant" (cli_resource_id gid)) json in
        fail_on_error response;
        Printf.printf "%sImage %s access granted to %s%s\n" green gid key reset
      end
      else if !revoke <> None then begin
        let (rid, key) = Option.get !revoke in
        let json = Printf.sprintf "{\"api_key\":\"%s\"}" (escape_json key) in
        let response = curl_post api_key (Printf.sprintf "/images/%s/revoke" (cli_resource_id rid)) json in
        fail_on_error response;
        Printf.printf "%sImage %s access revoked from %s%s\n" green rid key reset
      end
      else if !trusted_id <> "" then begin
        let response = curl_get api_key (Printf.sprintf "/images/%s/trusted" (cli_resource_id !trusted_id)) in
        fail_on_error response;
        let keys =
          match (try json_parse response with Json_error -> JNull) with
          | JObj fields ->
            let non_empty k = match List.assoc_opt k fields with Some (JArr (_ :: _) as a) -> Some a | _ -> None in
            (match non_empty "trusted_keys" with
             | Some (JArr l) -> l
             | _ -> (match non_empty "trusted" with Some (JArr l) -> l | _ -> []))
          | JArr l -> l
          | _ ->
            Printf.fprintf stderr "%sError: unexpected response: %s%s\n" red response reset;
            exit 1
        in
        if keys = [] then Printf.printf "No trusted API keys.\n";
        List.iter (fun k ->
          match k with
          | JStr v -> Printf.printf "%s\n" v
          | JObj f ->
            (match List.assoc_opt "api_key" f, List.assoc_opt "trusted_api_key" f with
             | Some (JStr v), _ -> Printf.printf "%s\n" v
             | _, Some (JStr v) -> Printf.printf "%s\n" v
             | _ -> Printf.printf "%s\n" (String.concat ", " (List.map fst f)))
          | JNum v -> Printf.printf "%s\n" v
          | _ -> ()) keys
      end
      else if !transfer <> None then begin
        let (tid, key) = Option.get !transfer in
        let json = Printf.sprintf "{\"to_api_key\":\"%s\"}" (escape_json key) in
        let response = curl_post api_key (Printf.sprintf "/images/%s/transfer" (cli_resource_id tid)) json in
        fail_on_error response;
        Printf.printf "%sImage %s transferred to %s%s\n" green tid key reset
      end
      else begin
        Printf.fprintf stderr "%sError: Use --list, --owned, --shared, --public, --info, --delete, --lock, --unlock, --publish, --visibility, --spawn, --clone, --grant, --revoke, --trusted, or --transfer%s\n" red reset;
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
    | ("--owned" | "--shared" | "--public" as f) :: rest ->
      list_filter := String.sub f 2 (String.length f - 2);
      parse_args true info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--description" :: d :: rest -> description := d; parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--grant" :: id :: key :: rest -> grant := Some (id, key); parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--revoke" :: id :: key :: rest -> revoke := Some (id, key); parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--trusted" :: id :: rest -> trusted_id := id; parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | "--transfer" :: id :: key :: rest -> transfer := Some (id, key); parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
    | ["--description"] -> usage_error "--description requires TEXT"
    | ["--trusted"] -> usage_error "--trusted requires image ID"
    | ["--grant"] | ["--grant"; _] -> usage_error "--grant requires image ID and API key"
    | ["--revoke"] | ["--revoke"; _] -> usage_error "--revoke requires image ID and API key"
    | ["--transfer"] | ["--transfer"; _] -> usage_error "--transfer requires image ID and API key"
    | _ :: rest -> parse_args list_mode info_id delete_id lock_id unlock_id publish_id source_type visibility_id visibility_mode spawn_id clone_id name ports rest
  in
  parse_args false "" "" "" "" "" "" "" "" "" "" "" "" args

(* ============================================================================
   CLI - paas logs (platform logs, partner keys)
   ============================================================================ *)

let paas_logs_help = String.concat "\n" [
    "Usage: un.ml paas logs [options]";
    "";
    "Fetch or stream PaaS production logs.";
    "";
    "Sources:";
    "  --all              All sources (default)";
    "  --api              API server logs";
    "  --portal           Portal server logs";
    "  --pool NODE        Pool node logs (e.g., cammy, ai)";
    "  --source SOURCE    Source string (api, portal, pool/cammy, all)";
    "";
    "Options:";
    "  --lines N, -n N    Number of lines (default: 100, max: 10000)";
    "  --since TIME       Time window: 1m, 5m, 15m, 1h, 6h, 1d (default: 5m)";
    "  --grep PATTERN     Filter log lines by pattern";
    "  --level LVL, -l    Min log level: debug, info, notice, warning, err, crit";
    "  --follow, -f       Follow logs in real-time (Ctrl+C to stop)";
    "  --json             Output raw JSON response";
    "  --cursor-file PATH Cursor file (default: ~/.unsandbox/paas_log_cursor)";
    "  -p KEY             Public key";
    "  -k KEY             Secret key";
    "  -h                 Show this help";
    "";
    "Requires a partner API key with log access enabled.";
  ]

(** Shared with every other SDK: ~/.unsandbox/paas_log_cursor *)
let default_log_cursor_path () =
  match get_home_dir () with
  | Some home -> Some (Filename.concat (Filename.concat home ".unsandbox") "paas_log_cursor")
  | None -> None

(** "<seconds>s" since our last successful fetch (at least 5s), or None *)
let read_log_cursor path_opt =
  match path_opt with
  | None -> None
  | Some path ->
  (* Never read through a symlink *)
  let is_link =
    (try (Unix.lstat path).Unix.st_kind = Unix.S_LNK
     with Unix.Unix_error _ -> false) in
  if is_link then None else
  match (try Some (String.trim (read_file path)) with _ -> None) with
  | Some s ->
    (match int_of_string_opt s with
     | Some ts when ts > 0 ->
       Some (Printf.sprintf "%ds" (max 5 (int_of_float (Unix.time ()) - ts)))
     | _ -> None)
  | None -> None

(** Best effort: unix seconds + "\n", 0600, atomic, never through a symlink *)
let write_log_cursor path_opt =
  match path_opt with
  | None -> ()
  | Some path ->
  try
    let dir = Filename.dirname path in
    (* Only our default ~/.unsandbox is created/chmodded; a custom
       --cursor-file never creates or changes its parent directory. *)
    if (match default_log_cursor_path () with
        | Some d -> d = path
        | None -> false) then begin
      (try Unix.mkdir dir 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
      (try Unix.chmod dir 0o700 with Unix.Unix_error _ -> ())
    end;
    write_private_file path (Printf.sprintf "%d\n" (int_of_float (Unix.time ())))
  with _ -> ()

(** One log entry: strings as-is, {source,line} as "%-12s %s", {line} as line *)
let print_log_entry entry =
  let scalar = function
    | JStr s -> s
    | JNum n -> n
    | JBool b -> string_of_bool b
    | JNull -> ""
    | JArr _ | JObj _ -> "" in
  match entry with
  | JObj fields ->
    let line = match List.assoc_opt "line" fields with Some v -> scalar v | None -> "" in
    (match List.assoc_opt "source" fields with
     | Some (JStr src) -> Printf.printf "%-12s %s\n" src line
     | _ -> print_endline line)
  | JNull -> print_endline "null"
  | other -> print_endline (scalar other)

(** stderr lines for a 402 / credit-403 / 429 [Api_error] *)
let paas_limit_lines status message url retry_after =
  if status = 429 then
    "Error: rate limited, retry later"
    :: (match retry_after with Some n -> [Printf.sprintf "Retry after %ds" n] | None -> [])
  else
    [Printf.sprintf "Error: HTTP %d payment required: %s" status message;
     (match url with
      | Some u -> Printf.sprintf "Top up credit: %s" u
      | None -> Printf.sprintf "Visit %s/buy-credit to add credit" portal_base)]

(** stderr lines for a non-200 logs response *)
let paas_error_lines status body headers =
  try
    check_http_limits status body headers;
    let detail =
      match extract_json_value body "message", extract_json_value body "error" with
      | Some m, _ when String.trim m <> "" -> Some (unescape_json m)
      | _, Some e when String.trim e <> "" -> Some (unescape_json e)
      | _ -> None in
    (match status, detail with
     | 0, _ -> ["Error: Network error fetching logs"]
     | 401, _ -> ["Error: HTTP 401 (auth failed)"]
     | 403, _ -> ["Error: HTTP 403 forbidden (log access not enabled for this key)"]
     | _, Some d -> [Printf.sprintf "Error: HTTP %d \xe2\x80\x94 %s" status d]
     | _, None -> [Printf.sprintf "Error: HTTP %d" status])
  with Api_error { status; message; url; retry_after } ->
    paas_limit_lines status message url retry_after

let print_error_lines lines = List.iter (fun l -> Printf.eprintf "%s\n%!" l) lines

(** paas logs --follow: SSE via curl -N, reconnecting with backoff
    (2s doubling to 30s, reset after a connection that lived > 30s). Fresh
    HMAC per connection. Never an overall max-time: curl -y 120 -Y 1 aborts
    a stream idle for 120s instead. *)
let paas_logs_follow public_key secret_key cursor source grep level =
  let path = logs_path ~stream:true source in
  Printf.eprintf "Streaming %s logs... (Ctrl+C to stop)\n%!" source;
  (* Private 0600 -K config holding the auth headers of this connection *)
  let auth_file = ref None in
  let remove_auth_file () =
    (match !auth_file with Some p -> (try Sys.remove p with _ -> ()) | None -> ());
    auth_file := None in
  Sys.set_signal Sys.sigint (Sys.Signal_handle (fun _ ->
    remove_auth_file ();
    write_log_cursor cursor;
    exit 0));
  let marker = "UNSB_HTTP_STATUS:" in
  let ml = String.length marker in
  let starts_with p l = String.length l >= String.length p && String.sub l 0 (String.length p) = p in
  let after p l = String.sub l (String.length p) (String.length l - String.length p) in
  let rec loop delay last_recv last_id reconnect =
    let since =
      if reconnect && last_recv > 0.0 then
        Some (Printf.sprintf "%ds" (max 10 (int_of_float (Unix.time () -. last_recv) + 5)))
      else None in
    let query = logs_query [("grep", grep); ("level", level); ("since", since); ("since_id", last_id)] in
    let auth_headers = build_auth_headers public_key secret_key "GET" path "" in
    let last_id_header = match last_id with
      | Some id -> " -H " ^ Filename.quote ("Last-Event-ID: " ^ id)
      | None -> "" in
    let cfg = write_private_temp "un_ocaml_cfg" ".cfg" auth_headers in
    auth_file := Some cfg;
    let cmd = Printf.sprintf "curl -sN --connect-timeout 30 -y 120 -Y 1 -w %s %s -K %s -H %s%s"
        (Filename.quote ("\n" ^ marker ^ "%{http_code}\n"))
        (Filename.quote (portal_base ^ path ^ query))
        (Filename.quote cfg) (Filename.quote "Accept: text/event-stream") last_id_header in
    let connected = Unix.time () in
    let status = ref 0 in
    let body = Buffer.create 256 in
    let last_recv = ref last_recv in
    let last_id = ref last_id in
    Fun.protect ~finally:remove_auth_file (fun () ->
    let ic = Unix.open_process_in cmd in
    (try
       while true do
         let line = input_line ic in
         let len = String.length line in
         let line = if len > 0 && line.[len - 1] = '\r' then String.sub line 0 (len - 1) else line in
         if starts_with marker line then
           status := (match int_of_string_opt (String.trim (String.sub line ml (String.length line - ml))) with
               | Some n -> n
               | None -> 0)
         else if starts_with "id:" line then
           last_id := Some (String.trim (after "id:" line))
         else if starts_with "data: " line then begin
           let data = after "data: " line in
           if data <> ":keepalive" then begin
             (match (try Some (json_parse data) with Json_error -> None) with
              | Some (JObj fields) ->
                if List.mem_assoc "line" fields then print_log_entry (JObj fields)
              | Some _ | None -> print_endline data);
             flush stdout;
             last_recv := Unix.time ()
           end
         end
         else if Buffer.length body < 65536 then begin
           Buffer.add_string body line;
           Buffer.add_char body '\n'
         end
       done
     with End_of_file -> ());
    ignore (Unix.close_process_in ic));
    let status = !status in
    let body = Buffer.contents body in
    if status = 401 || status = 403 || status = 402
       || (status >= 400 && status < 500 && status <> 429) then begin
      print_error_lines (paas_error_lines status body "");
      exit 1
    end;
    if status = 200 then write_log_cursor cursor;
    (* 200 end / network drop / idle timeout / 5xx / 429: back off, reconnect *)
    let delay = if Unix.time () -. connected > 30.0 then 2 else delay in
    Unix.sleepf (float_of_int delay);
    loop (min 30 (delay * 2)) !last_recv !last_id true
  in
  loop 2 0.0 None false

(** un.ml paas logs [options] *)
let paas_logs_command args =
  let source = ref "all" in
  let lines = ref 100 in
  let since = ref None in
  let grep = ref None in
  let level = ref None in
  let as_json = ref false in
  let follow = ref false in
  let cursor = ref (default_log_cursor_path ()) in
  let pk = ref None in
  let sk = ref None in
  let clamp v =
    match int_of_string_opt (String.trim v) with
    | Some n -> max 1 (min 10000 n)
    | None -> 1 in
  let rec parse = function
    | [] -> ()
    | ("-h" | "--help") :: _ ->
      prerr_endline paas_logs_help;
      exit 0
    | "-p" :: v :: rest -> pk := Some v; parse rest
    | "-k" :: v :: rest -> sk := Some v; parse rest
    | "--source" :: v :: rest -> source := v; parse rest
    | "--all" :: rest -> source := "all"; parse rest
    | "--api" :: rest -> source := "api"; parse rest
    | "--portal" :: rest -> source := "portal"; parse rest
    | "--pool" :: v :: rest -> source := "pool/" ^ v; parse rest
    | ("--lines" | "-n") :: v :: rest -> lines := clamp v; parse rest
    | "--since" :: v :: rest -> since := Some v; parse rest
    | "--grep" :: v :: rest -> grep := Some v; parse rest
    | ("--level" | "-l") :: v :: rest -> level := Some v; parse rest
    | "--json" :: rest -> as_json := true; parse rest
    | ("-f" | "--follow") :: rest -> follow := true; parse rest
    | "--cursor-file" :: v :: rest ->
      cursor := (if v = "" then default_log_cursor_path () else Some v); parse rest
    | arg :: rest when String.length arg > 14 && String.sub arg 0 14 = "--cursor-file=" ->
      let v = String.sub arg 14 (String.length arg - 14) in
      cursor := (if v = "" then default_log_cursor_path () else Some v); parse rest
    | "--cursor-file=" :: rest -> cursor := default_log_cursor_path (); parse rest
    | arg :: rest when String.length arg > 0 && arg.[0] <> '-' -> source := arg; parse rest
    | _ :: rest -> parse rest
  in
  parse args;
  (* Validate our source before touching credentials or our network *)
  (try ignore (logs_path ~stream:(!follow) !source)
   with Invalid_argument msg ->
     Printf.eprintf "Error: %s\n" msg;
     exit 1);
  let (public_key, secret_key) =
    match !pk, !sk with
    | Some p, Some s -> (p, s)
    | _ ->
      (try get_credentials ?public_key:(!pk) ?secret_key:(!sk) ()
       with Failure msg ->
         Printf.eprintf "Error: %s\n" msg;
         exit 1) in
  if !follow then paas_logs_follow public_key secret_key !cursor !source !grep !level
  else begin
    let since = match !since with
      | Some s -> s
      | None -> (match read_log_cursor !cursor with Some s -> s | None -> "5m") in
    let path = logs_path !source in
    let query = logs_query [
        ("lines", Some (string_of_int !lines));
        ("since", Some since);
        ("grep", !grep);
        ("level", !level);
      ] in
    let (status, body) =
      try portal_logs_get ~public_key ~secret_key path query
      with Api_error { status; message; url; retry_after } ->
        print_error_lines (paas_limit_lines status message url retry_after);
        exit 1 in
    if status <> 200 then begin
      print_error_lines (paas_error_lines status body "");
      exit 1
    end;
    write_log_cursor !cursor;
    if !as_json then print_endline body
    else begin
      let entries =
        match (try Some (json_parse body) with Json_error -> None) with
        | Some (JObj fields) ->
          (match List.assoc_opt "lines" fields with
           | Some (JArr entries) -> Some entries
           | _ -> None)
        | _ -> None in
      match entries with
      | Some entries -> List.iter print_log_entry entries
      | None ->
        Printf.eprintf "Error: Invalid response format\n";
        exit 1
    end
  end

(** un.ml paas <command> *)
let paas_command args =
  match args with
  | "logs" :: rest -> paas_logs_command rest
  | [] ->
    Printf.eprintf "Usage: un.ml paas <command> [options]\n\nCommands:\n  logs    Fetch or stream production logs\n";
    exit 1
  | cmd :: _ ->
    Printf.eprintf "Error: Unknown paas command '%s'\n" cmd;
    exit 1

let strip_account_arg args =
  let is_digits s =
    String.length s > 0 &&
    let rec check i =
      if i >= String.length s then true
      else (s.[i] >= '0' && s.[i] <= '9' && check (i + 1))
    in
    check 0
  in
  let set_account raw =
    let s = String.trim raw in
    if not (is_digits s) then begin
      Printf.fprintf stderr "Error: --account requires a non-negative integer, got: %s\n" raw;
      exit 1
    end;
    match int_of_string_opt s with
    | Some n when n >= 0 -> cli_account_index := n
    | _ ->
      Printf.fprintf stderr "Error: --account requires a non-negative integer, got: %s\n" raw;
      exit 1
  in
  let rec aux = function
    | [] -> []
    | ["--account"] ->
      Printf.fprintf stderr "Error: --account requires a non-negative integer\n";
      exit 1
    | "--account" :: n_str :: rest ->
      set_account n_str;
      aux rest
    | arg :: rest when String.length arg >= 10 && String.sub arg 0 10 = "--account=" ->
      set_account (String.sub arg 10 (String.length arg - 10));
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
    | ("session" | "service" | "key" | "snapshot" | "image" | "languages" | "paas") as sub :: rest -> sub :: rest
    | arg :: rest -> arg :: aux rest
  in
  aux args

(* Live snapshot of a session or service; --hot -> "hot": true *)
let cli_snapshot_create kind id =
  let name = !cli_snapshot_name in
  let hot = !cli_snapshot_hot in
  let snap_id =
    if kind = "session" then snapshot_session ?name ~hot id
    else snapshot_service ?name ~hot id
  in
  match snap_id with
  | Some sid -> Printf.printf "%sSnapshot created: %s%s\n" green sid reset
  | None ->
    Printf.fprintf stderr "%sError: snapshot response had no id%s\n" red reset;
    exit 1

let parse_vcpu_cli v =
  match int_of_string_opt v with
  | Some n when n >= 1 && n <= 8 -> n
  | _ ->
    Printf.fprintf stderr "%sError: --vcpu must be an integer between 1 and 8, got: %s%s\n" red v reset;
    exit 1

let snapshot_command args =
  let usage_error msg =
    Printf.fprintf stderr "%sError: %s%s\n" red msg reset;
    exit 1
  in
  let rec parse_args action clone_type name ports shell = function
    | [] ->
      (match action with
       | `List ->
         Printf.printf "%s\n" (snapshot_list ())
       | `Info id ->
         Printf.printf "%s\n" (snapshot_get (cli_resource_id id))
       | `Delete id ->
         if snapshot_delete (cli_resource_id id) then
           Printf.printf "%sSnapshot deleted: %s%s\n" green id reset
         else begin
           Printf.fprintf stderr "%sError: Failed to delete snapshot: %s%s\n" red id reset;
           exit 1
         end
       | `Restore id ->
         (match snapshot_restore (cli_resource_id id) with
          | Some rid -> Printf.printf "%sSnapshot restored: %s%s\n" green rid reset
          | None ->
            Printf.fprintf stderr "%sError: Failed to restore snapshot: %s%s\n" red id reset;
            exit 1)
       | `Lock id ->
         if snapshot_lock (cli_resource_id id) then
           Printf.printf "%sSnapshot locked: %s%s\n" green id reset
         else begin
           Printf.fprintf stderr "%sError: Failed to lock snapshot: %s%s\n" red id reset;
           exit 1
         end
       | `Unlock id ->
         if snapshot_unlock (cli_resource_id id) then
           Printf.printf "%sSnapshot unlocked: %s%s\n" green id reset
         else begin
           Printf.fprintf stderr "%sError: Failed to unlock snapshot: %s%s\n" red id reset;
           exit 1
         end
       | `Clone id ->
         (match clone_type with
          | None ->
            Printf.fprintf stderr "%sError: --type (session|service) required for --clone%s\n" red reset;
            exit 1
          | Some ct ->
            let ports = match ports with Some p -> Some (cli_ports p) | None -> None in
            (match snapshot_clone (cli_resource_id id) ~clone_type:ct ?name ?ports ?shell () with
             | Some cid -> Printf.printf "%sSnapshot cloned: %s%s\n" green cid reset
             | None ->
               Printf.fprintf stderr "%sError: Failed to clone snapshot: %s%s\n" red id reset;
               exit 1))
       | `None ->
         Printf.fprintf stderr "%sError: Use --list/-l, --info ID, --delete ID, --restore ID, --lock ID, --unlock ID, or --clone ID --type TYPE%s\n" red reset;
         exit 1)
    | ("--list" | "-l") :: rest -> parse_args `List clone_type name ports shell rest
    | "--info" :: id :: rest -> parse_args (`Info id) clone_type name ports shell rest
    | ["--info"] -> usage_error "--info requires snapshot ID"
    | "--delete" :: id :: rest -> parse_args (`Delete id) clone_type name ports shell rest
    | ["--delete"] -> usage_error "--delete requires snapshot ID"
    | "--restore" :: id :: rest -> parse_args (`Restore id) clone_type name ports shell rest
    | ["--restore"] -> usage_error "--restore requires snapshot ID"
    | "--lock" :: id :: rest -> parse_args (`Lock id) clone_type name ports shell rest
    | ["--lock"] -> usage_error "--lock requires snapshot ID"
    | "--unlock" :: id :: rest -> parse_args (`Unlock id) clone_type name ports shell rest
    | ["--unlock"] -> usage_error "--unlock requires snapshot ID"
    | "--clone" :: id :: rest -> parse_args (`Clone id) clone_type name ports shell rest
    | ["--clone"] -> usage_error "--clone requires snapshot ID"
    | ("--type" | "--clone-type") :: t :: rest -> parse_args action (Some t) name ports shell rest
    | [("--type" | "--clone-type")] -> usage_error "--type requires session or service"
    | "--name" :: n :: rest -> parse_args action clone_type (Some n) ports shell rest
    | ["--name"] -> usage_error "--name requires a value"
    | "--ports" :: p :: rest -> parse_args action clone_type name (Some p) shell rest
    | ["--ports"] -> usage_error "--ports requires comma-separated ports"
    | ("--shell" | "-s") :: sh :: rest -> parse_args action clone_type name ports (Some sh) rest
    | [("--shell" | "-s")] -> usage_error "--shell requires a value"
    | arg :: rest ->
      if String.length arg > 0 && arg.[0] = '-' then
        usage_error ("Unknown option: " ^ arg)
      else
        parse_args action clone_type name ports shell rest
  in
  parse_args `None None None None None args

let main () =
  Random.self_init ();
  let raw_args = Array.to_list Sys.argv in
  let args = strip_account_arg (strip_os_arg (List.tl raw_args)) in
  match args with
  | [] ->
    Printf.printf "Usage: un.ml [--account N] [options] <source_file>\n";
    Printf.printf "       un.ml [--account N] session [options]\n";
    Printf.printf "       un.ml [--account N] service [options]\n";
    Printf.printf "       un.ml [--account N] snapshot [options]\n";
    Printf.printf "       un.ml [--account N] image [options]\n";
    Printf.printf "       un.ml [--account N] service env <action> <service_id>\n";
    Printf.printf "       un.ml languages [--json]\n";
    Printf.printf "       un.ml key [--buy-credit]      (buy credit)\n";
    Printf.printf "       un.ml key --rotate [--otp CODE]\n";
    Printf.printf "       un.ml paas logs [options]\n\n";
    Printf.printf "Commands:\n";
    Printf.printf "  paas logs     Fetch or stream platform logs (partner keys; see paas logs -h)\n\n";
    Printf.printf "Global options:\n";
    Printf.printf "  --account N    Use accounts.csv row N (bypasses env vars)\n";
    Printf.printf "  --os OS        Target OS: linux (default) or freebsd (execute, session, service)\n\n";
    Printf.printf "Session options: --list, --kill ID, --boost ID [--vcpu/-v N], --unboost ID, --shell/-s SHELL, --tmux, --screen, --snapshot ID\n";
    Printf.printf "Service options: --list, --info ID, --logs ID, --tail ID, --name, --ports, --domains, --add-domain ID, --remove-domain ID, --set-domains ID, --show-freeze-page ID, --no-show-freeze-page ID, --auto-unfreeze ID, --no-auto-unfreeze ID, --fork ID [--name NAME] [--ports PORTS] [-v|--vcpu N] [-n|--network MODE] [--no-start] [--json], --cron ID [--json], --cron-set ID SCHEDULE COMMAND [--max-unattended N] [--json], --cron-sync ID [--max-unattended N] [--json], --cron-clear ID [--json], --bootstrap, --bootstrap-file, --dump-bootstrap ID [FILE], --dump-file FILE, -e KEY=VALUE, --env-file FILE\n";
    Printf.printf "Service env commands: status, set, export, delete\n";
    Printf.printf "Image options: --list, --owned, --shared, --public, --info ID, --delete ID,\n";
    Printf.printf "               --lock ID, --unlock ID, --publish ID --source-type TYPE,\n";
    Printf.printf "               --description TEXT (with --publish/--clone), --visibility ID MODE,\n";
    Printf.printf "               --spawn ID, --clone ID, --name NAME, --ports PORTS,\n";
    Printf.printf "               --grant ID KEY, --revoke ID KEY, --trusted ID, --transfer ID KEY\n";
    Printf.printf "Languages options: --json (output as JSON array)\n";
    exit 1
  | "languages" :: rest ->
    let json_output = List.mem "--json" rest in
    languages_command json_output
  | "snapshot" :: rest ->
    snapshot_command rest
  | "image" :: rest ->
    image_command rest
  | "paas" :: rest ->
    paas_command rest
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
    let rec parse_session action shell network vcpu multiplexer = function
      | [] ->
        (match !cli_snapshot_id with
         | Some id -> cli_snapshot_create "session" id
         | None -> session_command ~multiplexer action shell network vcpu input_files)
      | "--snapshot" :: id :: rest -> cli_snapshot_id := Some id; parse_session action shell network vcpu multiplexer rest
      | "--snapshot-name" :: n :: rest -> cli_snapshot_name := Some n; parse_session action shell network vcpu multiplexer rest
      | "--hot" :: rest -> cli_snapshot_hot := true; parse_session action shell network vcpu multiplexer rest
      | "--list" :: rest -> parse_session "list" shell network vcpu multiplexer rest
      | "--kill" :: id :: rest -> parse_session "kill" (Some id) network vcpu multiplexer rest
      | "--freeze" :: id :: rest -> parse_session "freeze" (Some id) network vcpu multiplexer rest
      | "--freeze" :: [] ->
        Printf.fprintf stderr "Error: --freeze requires session ID\n";
        exit 1
      | "--unfreeze" :: id :: rest -> parse_session "unfreeze" (Some id) network vcpu multiplexer rest
      | "--unfreeze" :: [] ->
        Printf.fprintf stderr "Error: --unfreeze requires session ID\n";
        exit 1
      | "--boost" :: id :: rest -> parse_session "boost" (Some id) network vcpu multiplexer rest
      | "--boost" :: [] ->
        Printf.fprintf stderr "Error: --boost requires session ID\n";
        exit 1
      | "--unboost" :: id :: rest -> parse_session "unboost" (Some id) network vcpu multiplexer rest
      | "--unboost" :: [] ->
        Printf.fprintf stderr "Error: --unboost requires session ID\n";
        exit 1
      | "--shell" :: sh :: rest | "-s" :: sh :: rest -> parse_session action (Some sh) network vcpu multiplexer rest
      | "--tmux" :: rest -> parse_session action shell network vcpu (Some "tmux") rest
      | "--screen" :: rest -> parse_session action shell network vcpu (Some "screen") rest
      | ("-n" | "--network") :: net :: rest -> parse_session action shell (Some net) vcpu multiplexer rest
      | ("-v" | "--vcpu") :: v :: rest ->
        let n = parse_vcpu_cli v in
        parse_session action shell network (Some n) multiplexer rest
      | ("-v" | "--vcpu") :: [] ->
        Printf.fprintf stderr "Error: --vcpu requires a value (1-8)\n";
        exit 1
      | ("-f" | "--file" | "-F" | "--file-path") :: _ :: rest -> parse_session action shell network vcpu multiplexer rest (* skip file flags, already parsed *)
      | arg :: rest ->
        if String.length arg > 0 && arg.[0] = '-' then begin
          Printf.fprintf stderr "Unknown option: %s\n" arg;
          Printf.fprintf stderr "Usage: un.ml session [options]\n";
          exit 1
        end else
          parse_session action shell network vcpu multiplexer rest
    in
    parse_session "create" None None None None rest
  | "service" :: rest ->
    let input_files = parse_input_files [] rest in
    let rec parse_envs acc = function
      | [] -> List.rev acc
      | ("-e" | "--env") :: kv :: rest -> parse_envs (kv :: acc) rest
      | _ :: rest -> parse_envs acc rest
    in
    let envs = parse_envs [] rest in
    let rec parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file = function
      | [] ->
        if !cli_fork_no_start && !cli_fork_id = None then begin
          Printf.fprintf stderr "%sError: --no-start applies to --fork%s\n" red reset;
          exit 1
        end;
        if !cli_max_unattended <> None && (!cli_cron_mode <> Some "set" && !cli_cron_mode <> Some "sync") then begin
          Printf.fprintf stderr "%sError: --max-unattended applies only to --cron-set or --cron-sync%s\n" red reset;
          exit 1
        end;
        (match !cli_cron_mode, !cli_cron_id with
         | Some cmode, Some cid ->
           cli_service_cron cmode cid !cli_cron_schedule !cli_cron_command !cli_max_unattended !cli_fork_json
         | _ ->
           (match !cli_fork_id with
            | Some fid ->
              cli_service_fork fid name ports vcpu network !cli_fork_no_start !cli_fork_json
            | None ->
              (match !cli_snapshot_id with
               | Some id -> cli_snapshot_create "service" id
               | None ->
                 if (action = "add_domain" || action = "remove_domain" || action = "set_domains") && !cli_service_domains = None then begin
                   let flag = match action with
                     | "add_domain" -> "--add-domain"
                     | "remove_domain" -> "--remove-domain"
                     | _ -> "--set-domains"
                   in
                   Printf.fprintf stderr "%sError: --domains required with %s%s\n" red flag reset;
                   exit 1
                 end;
                 service_command action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand input_files envs env_file)))
      | "--snapshot" :: id :: rest -> cli_snapshot_id := Some id; parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--snapshot-name" :: n :: rest -> cli_snapshot_name := Some n; parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--hot" :: rest -> cli_snapshot_hot := true; parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "env" :: env_action :: target :: rest when not (String.length target > 0 && target.[0] = '-') ->
        parse_service "env_cmd" (Some env_action) (Some target) bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "env" :: env_action :: rest ->
        parse_service "env_cmd" (Some env_action) None bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--list" :: rest -> parse_service "list" name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--info" :: id :: rest -> parse_service "info" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--logs" :: id :: rest -> parse_service "logs" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--logs" :: [] ->
        Printf.fprintf stderr "Error: --logs requires service ID\n";
        exit 1
      | "--tail" :: id :: rest -> parse_service "tail" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--tail" :: [] ->
        Printf.fprintf stderr "Error: --tail requires service ID\n";
        exit 1
      | "--freeze" :: id :: rest -> parse_service "sleep" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--unfreeze" :: id :: rest -> parse_service "wake" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--lock" :: id :: rest -> parse_service "lock" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--lock" :: [] ->
        Printf.fprintf stderr "Error: --lock requires service ID\n";
        exit 1
      | "--unlock" :: id :: rest -> parse_service "unlock" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--unlock" :: [] ->
        Printf.fprintf stderr "Error: --unlock requires service ID\n";
        exit 1
      | "--destroy" :: id :: rest -> parse_service "destroy" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--redeploy" :: id :: rest -> parse_service "redeploy" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--resize" :: id :: rest -> parse_service "resize" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--vcpu" :: v :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network (Some (parse_vcpu_cli v)) unfreeze_on_demand env_file rest
      | "--vcpu" :: [] ->
        Printf.fprintf stderr "Error: --vcpu requires a value (1-8)\n";
        exit 1
      | "--execute" :: id :: "--command" :: cmd :: rest -> parse_service "execute" (Some id) ports (Some cmd) bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--dump-bootstrap" :: id :: file :: rest when String.length file > 0 && file.[0] <> '-' ->
        parse_service "dump_bootstrap" (Some id) ports bootstrap (Some file) service_type network vcpu unfreeze_on_demand env_file rest
      | "--dump-bootstrap" :: id :: rest ->
        parse_service "dump_bootstrap" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--dump-file" :: file :: rest when String.length file > 0 && file.[0] <> '-' ->
        parse_service action name ports bootstrap (Some file) service_type network vcpu unfreeze_on_demand env_file rest
      | "--dump-file" :: _ ->
        Printf.fprintf stderr "Error: --dump-file requires a file path\n";
        exit 1
      | "--name" :: n :: rest -> parse_service "create" (Some n) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--ports" :: p :: rest -> parse_service action name (Some p) bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--bootstrap" :: b :: rest -> parse_service action name ports (Some b) bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--bootstrap-file" :: f :: rest -> parse_service action name ports bootstrap (Some f) service_type network vcpu unfreeze_on_demand env_file rest
      | "--type" :: t :: rest -> parse_service action name ports bootstrap bootstrap_file (Some t) network vcpu unfreeze_on_demand env_file rest
      | ("-n" | "--network") :: net :: rest -> parse_service action name ports bootstrap bootstrap_file service_type (Some net) vcpu unfreeze_on_demand env_file rest
      | "-v" :: v :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network (Some (parse_vcpu_cli v)) unfreeze_on_demand env_file rest
      | "-v" :: [] ->
        Printf.fprintf stderr "Error: -v requires a value (1-8)\n";
        exit 1
      | "--env-file" :: f :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand (Some f) rest
      | "--domains" :: d :: rest -> cli_service_domains := Some d; parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--domains" :: [] ->
        Printf.fprintf stderr "%sError: --domains requires a value%s\n" red reset;
        exit 1
      | "--add-domain" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "add_domain" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--add-domain" :: _ ->
        Printf.fprintf stderr "%sError: --add-domain requires a service ID%s\n" red reset;
        exit 1
      | "--remove-domain" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "remove_domain" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--remove-domain" :: _ ->
        Printf.fprintf stderr "%sError: --remove-domain requires a service ID%s\n" red reset;
        exit 1
      | "--set-domains" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "set_domains" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--set-domains" :: _ ->
        Printf.fprintf stderr "%sError: --set-domains requires a service ID%s\n" red reset;
        exit 1
      | "--unfreeze-on-demand" :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu true env_file rest
      | "--set-unfreeze-on-demand" :: id :: enabled :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "set_unfreeze_on_demand" (Some id) (Some enabled) bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--set-unfreeze-on-demand" :: _ ->
        Printf.fprintf stderr "%sError: --set-unfreeze-on-demand requires <service_id> <true|false>%s\n" red reset;
        exit 1
      | "--show-freeze-page" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "show_freeze_page" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--show-freeze-page" :: _ ->
        Printf.fprintf stderr "%sError: --show-freeze-page requires a service ID%s\n" red reset;
        exit 1
      | "--no-show-freeze-page" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "no_show_freeze_page" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--no-show-freeze-page" :: _ ->
        Printf.fprintf stderr "%sError: --no-show-freeze-page requires a service ID%s\n" red reset;
        exit 1
      | "--auto-unfreeze" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "auto_unfreeze" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--auto-unfreeze" :: _ ->
        Printf.fprintf stderr "%sError: --auto-unfreeze requires a service ID%s\n" red reset;
        exit 1
      | "--no-auto-unfreeze" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        parse_service "no_auto_unfreeze" (Some id) ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--no-auto-unfreeze" :: _ ->
        Printf.fprintf stderr "%sError: --no-auto-unfreeze requires a service ID%s\n" red reset;
        exit 1
      | "--fork" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        if !cli_fork_id <> None || !cli_cron_mode <> None then begin
          Printf.fprintf stderr "%sError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified%s\n" red reset;
          exit 1
        end;
        cli_fork_id := Some id;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--fork" :: _ ->
        Printf.fprintf stderr "%sError: --fork requires a service ID%s\n" red reset;
        exit 1
      | "--cron" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        if !cli_fork_id <> None || !cli_cron_mode <> None then begin
          Printf.fprintf stderr "%sError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified%s\n" red reset;
          exit 1
        end;
        cli_cron_mode := Some "get";
        cli_cron_id := Some id;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--cron" :: _ ->
        Printf.fprintf stderr "%sError: --cron requires a service ID%s\n" red reset;
        exit 1
      | "--cron-set" :: id :: sched :: cmd :: rest when String.length id > 0 && id.[0] <> '-' ->
        if !cli_fork_id <> None || !cli_cron_mode <> None then begin
          Printf.fprintf stderr "%sError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified%s\n" red reset;
          exit 1
        end;
        if String.trim sched = "" then begin
          Printf.fprintf stderr "%sError: --cron-set schedule must not be empty%s\n" red reset;
          exit 1
        end;
        if String.trim cmd = "" then begin
          Printf.fprintf stderr "%sError: --cron-set command must not be empty%s\n" red reset;
          exit 1
        end;
        cli_cron_mode := Some "set";
        cli_cron_id := Some id;
        cli_cron_schedule := Some sched;
        cli_cron_command := Some cmd;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--cron-set" :: _ ->
        Printf.fprintf stderr "%sError: --cron-set requires <service_id> <schedule> <command>%s\n" red reset;
        exit 1
      | "--cron-sync" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        if !cli_fork_id <> None || !cli_cron_mode <> None then begin
          Printf.fprintf stderr "%sError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified%s\n" red reset;
          exit 1
        end;
        cli_cron_mode := Some "sync";
        cli_cron_id := Some id;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--cron-sync" :: _ ->
        Printf.fprintf stderr "%sError: --cron-sync requires a service ID%s\n" red reset;
        exit 1
      | "--cron-clear" :: id :: rest when String.length id > 0 && id.[0] <> '-' ->
        if !cli_fork_id <> None || !cli_cron_mode <> None then begin
          Printf.fprintf stderr "%sError: only one of --fork, --cron, --cron-set, --cron-sync, --cron-clear may be specified%s\n" red reset;
          exit 1
        end;
        cli_cron_mode := Some "clear";
        cli_cron_id := Some id;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--cron-clear" :: _ ->
        Printf.fprintf stderr "%sError: --cron-clear requires a service ID%s\n" red reset;
        exit 1
      | "--max-unattended" :: v :: rest ->
        cli_max_unattended := Some (parse_max_unattended_cli v);
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--max-unattended" :: [] ->
        Printf.fprintf stderr "%sError: --max-unattended requires an integer 1-100%s\n" red reset;
        exit 1
      | "--no-start" :: rest ->
        cli_fork_no_start := true;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | "--json" :: rest ->
        cli_fork_json := true;
        parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
      | ("-e" | "--env") :: _ :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest (* skip -e/--env, already parsed *)
      | ("-f" | "--file" | "-F" | "--file-path") :: _ :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest (* skip file flags, already parsed *)
      | _ :: rest -> parse_service action name ports bootstrap bootstrap_file service_type network vcpu unfreeze_on_demand env_file rest
    in
    parse_service "create" None None None None None None None false None rest
  | args ->
    let rec parse_execute file env_vars input_files artifacts out_dir network vcpu = function
      | [] -> execute_command file env_vars (List.rev input_files) artifacts out_dir network vcpu
      | ("-e" | "--env") :: kv :: rest ->
        (try
          let eq_pos = String.index kv '=' in
          let k = String.sub kv 0 eq_pos in
          let v = String.sub kv (eq_pos + 1) (String.length kv - eq_pos - 1) in
          parse_execute file ((k, v) :: env_vars) input_files artifacts out_dir network vcpu rest
        with Not_found -> parse_execute file env_vars input_files artifacts out_dir network vcpu rest)
      | ("-f" | "--file") :: f :: rest ->
        if Sys.file_exists f then
          parse_execute file env_vars ((f, false) :: input_files) artifacts out_dir network vcpu rest
        else begin
          Printf.fprintf stderr "Error: File not found: %s\n" f;
          exit 1
        end
      | (("-f" | "--file") as flag) :: [] ->
        Printf.fprintf stderr "Error: %s requires a value\n" flag;
        exit 1
      | ("-F" | "--file-path") :: f :: rest ->
        if Sys.file_exists f then
          parse_execute file env_vars ((f, true) :: input_files) artifacts out_dir network vcpu rest
        else begin
          Printf.fprintf stderr "Error: File not found: %s\n" f;
          exit 1
        end
      | (("-F" | "--file-path") as flag) :: [] ->
        Printf.fprintf stderr "Error: %s requires a value\n" flag;
        exit 1
      | ("-a" | "--artifacts") :: rest -> parse_execute file env_vars input_files true out_dir network vcpu rest
      | ("-o" | "--output") :: dir :: rest -> parse_execute file env_vars input_files true (Some dir) network vcpu rest
      | ("-n" | "--network") :: net :: rest -> parse_execute file env_vars input_files artifacts out_dir (Some net) vcpu rest
      | ("-v" | "--vcpu") :: v :: rest -> parse_execute file env_vars input_files artifacts out_dir network (Some (parse_vcpu_cli v)) rest
      | ("-v" | "--vcpu") :: [] ->
        Printf.fprintf stderr "Error: --vcpu requires a value (1-8)\n";
        exit 1
      | arg :: rest ->
        if file = "" && String.length arg > 0 && String.get arg 0 <> '-' then
          parse_execute arg env_vars input_files artifacts out_dir network vcpu rest
        else
          parse_execute file env_vars input_files artifacts out_dir network vcpu rest
    in
    parse_execute "" [] [] false None None None args

(* CLI entry: 402 / 429 print a clean message (+ top-up link / retry hint) *)
let () =
  try main () with
  | Api_error { status; message; url; retry_after } ->
    List.iter (fun l -> Printf.fprintf stderr "%s%s%s\n" red l reset)
      (api_error_lines status message url retry_after);
    exit 1
