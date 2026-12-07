#!/usr/bin/env ocaml
(* OCaml QR test via libqrencode's native C API, using OCaml's built-in
   C interface (external + C stubs) - same library and call as test/qr.c.

   The base image has no ctypes, so we build a one-function stub library
   with ocamlmklib and #load it into this toplevel; libqrencode does the
   encoding in-process. The shebang selects the `ocaml` toplevel runner. *)

let dir = "/tmp/qr_ocaml_ffi"

let write_file path contents =
  let oc = open_out path in
  output_string oc contents;
  close_out oc

let () =
  (try Sys.mkdir dir 0o755 with Sys_error _ -> ());
  write_file (Filename.concat dir "qrffi_stubs.c") {|
#include <caml/mlvalues.h>
#include <caml/fail.h>
#include <qrencode.h>

value qrffi_width(value text) {
    QRcode *qr = QRcode_encodeString(String_val(text), 0, QR_ECLEVEL_M, QR_MODE_8, 1);
    int w;
    if (qr == NULL) caml_failwith("QRcode_encodeString failed");
    w = qr->width;
    QRcode_free(qr);
    return Val_int(w);
}
|};
  write_file (Filename.concat dir "qrffi.ml")
    "external width : string -> int = \"qrffi_width\"\n";
  let cmd =
    Printf.sprintf
      "cd %s && ocamlc -c qrffi_stubs.c && ocamlmklib -o qrffi qrffi_stubs.o qrffi.ml -lqrencode"
      (Filename.quote dir)
  in
  if Sys.command cmd <> 0 then failwith "building qrffi stubs failed"
;;

#directory "/tmp/qr_ocaml_ffi";;
#load "qrffi.cma";;

let () =
  Printf.printf "QR:unsandbox-qr-ok:ROWS:%d\n" (Qrffi.width "unsandbox-qr-ok")
