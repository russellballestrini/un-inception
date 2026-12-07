// Deno QR test via libqrencode's native C API, using Deno's built-in FFI
// (Deno.dlopen) - same library and call as test/qr.c. Runs under
// `deno run -A`. (Node/TypeScript keeps using test/qr.ts.)
const lib = Deno.dlopen("libqrencode.so.4", {
  QRcode_encodeString: {
    parameters: ["buffer", "i32", "i32", "i32", "i32"],
    result: "pointer",
  },
  QRcode_free: { parameters: ["pointer"], result: "void" },
});

const QR_ECLEVEL_M = 1;
const QR_MODE_8 = 2;

const text = new TextEncoder().encode("unsandbox-qr-ok\0");
const qr = lib.symbols.QRcode_encodeString(text, 0, QR_ECLEVEL_M, QR_MODE_8, 1);
if (qr === null) {
  console.error("QRcode_encodeString failed");
  Deno.exit(1);
}
// struct QRcode { int version; int width; unsigned char *data; }
const rows = new Deno.UnsafePointerView(qr).getInt32(4);
lib.symbols.QRcode_free(qr);
lib.close();
console.log(`QR:unsandbox-qr-ok:ROWS:${rows}`);
