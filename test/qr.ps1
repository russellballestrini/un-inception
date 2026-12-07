# PowerShell QR test via libqrencode's native C API, using Add-Type to
# compile a C# P/Invoke binding in-process - same library and call as
# test/qr.c.
Add-Type -TypeDefinition @"
using System;
using System.Runtime.InteropServices;

public static class QREncode {
    [StructLayout(LayoutKind.Sequential)]
    public struct QRcode {
        public int version;
        public int width;
        public IntPtr data;
    }

    public const int QR_ECLEVEL_M = 1;
    public const int QR_MODE_8 = 2;

    [DllImport("libqrencode.so.4", CallingConvention = CallingConvention.Cdecl)]
    public static extern IntPtr QRcode_encodeString(
        [MarshalAs(UnmanagedType.LPUTF8Str)] string text,
        int version, int level, int hint, int casesensitive);

    [DllImport("libqrencode.so.4", CallingConvention = CallingConvention.Cdecl)]
    public static extern void QRcode_free(IntPtr qrcode);

    public static int Width(string text) {
        IntPtr p = QRcode_encodeString(text, 0, QR_ECLEVEL_M, QR_MODE_8, 1);
        if (p == IntPtr.Zero) throw new Exception("QRcode_encodeString failed");
        try {
            return Marshal.PtrToStructure<QRcode>(p).width;
        } finally {
            QRcode_free(p);
        }
    }
}
"@

$rows = [QREncode]::Width("unsandbox-qr-ok")
Write-Output "QR:unsandbox-qr-ok:ROWS:$rows"
