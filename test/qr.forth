\ Forth QR test via libqrencode's native C API, using Gforth's built-in
\ libcc C interface (\c + c-function) - same library and call as test/qr.c.
\
\ Gforth 0.7.3 builds libcc wrappers with GNU libtool, which is not in the
\ sandbox image (it would fail with "libtool compile failed"). We plug a
\ gcc-only build step into Gforth's compile-wrapper-function hook; the
\ wrapper is still generated, loaded (open-lib) and called by Gforth's
\ own C interface, and libqrencode does the encoding in-process.

: qr-compile-wrapper ( -- )
    lib-handle 0= if
        c-source-file close-file throw
        0 c-source-file-id !
        s" gcc -shared -fPIC -O -o " lib-filename 2@ s+ s" .so " append
        lib-filename 2@ append s" .c -lqrencode" append
        2dup system drop free throw $? abort" gcc compile failed"
        lib-filename 2@ s" .so" s+ 2dup open-lib >r drop free throw r>
        dup 0= abort" open-lib failed"
        lib-handle-addr @ !
    endif
    lib-filename 2@ drop free throw 0 0 lib-filename 2! ;
' qr-compile-wrapper is compile-wrapper-function

\c #include <qrencode.h>
\c static int qr_width(const char *text) {
\c   QRcode *qr = QRcode_encodeString(text, 0, QR_ECLEVEL_M, QR_MODE_8, 1);
\c   int w;
\c   if (!qr) return -1;
\c   w = qr->width;
\c   QRcode_free(qr);
\c   return w;
\c }
c-function qr-width qr_width a -- n

s\" unsandbox-qr-ok\0" drop qr-width
dup 0< [if] ." QRcode_encodeString failed" cr 1 (bye) [then]
." QR:unsandbox-qr-ok:ROWS:" 0 .r cr
bye
