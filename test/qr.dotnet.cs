// .NET QR test via libqrencode's native C API, using C# P/Invoke
// (DllImport) - same library and call as test/qr.c. Builds under a plain
// `dotnet new console` project with no NuGet packages. (Mono `csharp` keeps
// using test/qr.cs with QRCoder.)
using System;
using System.Runtime.InteropServices;

static class Program {
    [StructLayout(LayoutKind.Sequential)]
    struct QRcode {
        public int version;
        public int width;
        public IntPtr data;
    }

    const int QR_ECLEVEL_M = 1;
    const int QR_MODE_8 = 2;

    [DllImport("libqrencode.so.4", CallingConvention = CallingConvention.Cdecl)]
    static extern IntPtr QRcode_encodeString(
        [MarshalAs(UnmanagedType.LPUTF8Str)] string text,
        int version, int level, int hint, int casesensitive);

    [DllImport("libqrencode.so.4", CallingConvention = CallingConvention.Cdecl)]
    static extern void QRcode_free(IntPtr qrcode);

    static int Main() {
        IntPtr p = QRcode_encodeString("unsandbox-qr-ok", 0, QR_ECLEVEL_M, QR_MODE_8, 1);
        if (p == IntPtr.Zero) {
            Console.Error.WriteLine("QRcode_encodeString failed");
            return 1;
        }
        int rows = Marshal.PtrToStructure<QRcode>(p).width;
        QRcode_free(p);
        Console.WriteLine($"QR:unsandbox-qr-ok:ROWS:{rows}");
        return 0;
    }
}
