#!/usr/bin/env raku
# Raku QR test via libqrencode's native C API, using Raku's built-in
# NativeCall - same library and call as test/qr.c.
use NativeCall;

class QRcode is repr('CStruct') {
    has int32   $.version;
    has int32   $.width;
    has Pointer $.data;
}

constant QR_ECLEVEL_M = 1;
constant QR_MODE_8    = 2;

sub QRcode_encodeString(Str is encoded('utf8'), int32, int32, int32, int32 --> QRcode)
    is native('qrencode', v4) { * }
sub QRcode_free(QRcode) is native('qrencode', v4) { * }

my $qr = QRcode_encodeString("unsandbox-qr-ok", 0, QR_ECLEVEL_M, QR_MODE_8, 1);
die "QRcode_encodeString failed" unless $qr.defined;
my $rows = $qr.width;
QRcode_free($qr);
say "QR:unsandbox-qr-ok:ROWS:$rows";
