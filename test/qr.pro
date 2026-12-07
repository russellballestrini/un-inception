% Prolog QR test via libqrencode's native C API, using SWI-Prolog's
% built-in foreign language interface (SWI-Prolog.h + load_foreign_library)
% - same library and call as test/qr.c.
%
% SWI-Prolog has no libffi-style dynamic caller in the base install, so we
% build a tiny foreign predicate with SWI's own configured C compiler
% (prolog flag c_cc) and load it in-process; libqrencode does the encoding.

:- initialization(main, main).

qr_c_source("
#include <SWI-Prolog.h>
#include <qrencode.h>

static foreign_t pl_qr_width(term_t text, term_t width) {
    char *s;
    QRcode *qr;
    int w;
    if (!PL_get_chars(text, &s, CVT_ATOM|CVT_STRING|REP_UTF8|CVT_EXCEPTION))
        return FALSE;
    qr = QRcode_encodeString(s, 0, QR_ECLEVEL_M, QR_MODE_8, 1);
    if (!qr)
        return PL_warning(\"QRcode_encodeString failed\");
    w = qr->width;
    QRcode_free(qr);
    return PL_unify_integer(width, w);
}

install_t install(void) {
    PL_register_foreign(\"qr_width\", 2, pl_qr_width, 0);
}
").

build_qr_foreign(So) :-
    tmp_file(qr_pl, Base),
    atom_concat(Base, '.c', C),
    atom_concat(Base, '.so', So),
    qr_c_source(Src),
    setup_call_cleanup(open(C, write, Out), write(Out, Src), close(Out)),
    current_prolog_flag(home, Home),
    atom_concat(Home, '/include', Inc),
    atom_concat('-I', Inc, IncFlag),
    (   current_prolog_flag(c_cc, CC), is_absolute_file_name(CC)
    ->  Exe = CC
    ;   current_prolog_flag(c_cc, CC)
    ->  Exe = path(CC)
    ;   Exe = path(gcc)
    ),
    process_create(Exe,
                   ['-shared', '-fPIC', IncFlag, '-o', So, C, '-lqrencode'],
                   [process(Pid)]),
    process_wait(Pid, exit(0)).

main :-
    build_qr_foreign(So),
    load_foreign_library(So),
    qr_width("unsandbox-qr-ok", W),
    format("QR:unsandbox-qr-ok:ROWS:~w~n", [W]).
