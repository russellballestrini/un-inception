% Prolog QR code via libqrencode C FFI
:- use_module(library(ctypes)).

:- use_foreign_library(foreign(qrencode)).

% Define the struct layout: { int version, int width, unsigned char *data }
qr_width(Text, Width) :-
    c_alloc(CText, char[]),
    c_store(CText, Text),
    c_load(CText, CTextPtr),
    load_foreign_library(libqrencode, Lib),
    c_function(Lib, 'QRcode_encodeString',
        [pointer, int, int, int, int], pointer, EncFn),
    c_call(EncFn, [CTextPtr, 0, 1, 2, 1], QRPtr),
    c_load(QRPtr[1], Width),
    c_function(Lib, 'QRcode_free', [pointer], void, FreeFn),
    c_call(FreeFn, [QRPtr], _).

main :-
    qr_width("unsandbox-qr-ok", W),
    format('QR:unsandbox-qr-ok:ROWS:~w~n', [W]),
    halt.

:- initialization(main).
