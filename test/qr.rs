// QR test via libqrencode's native C API (same library and call as
// test/qr.c, test/qr.zig, test/qr.v). Single-file: builds with bare
// `rustc qr.rs` (links -lqrencode), no Cargo crates required.
use std::ffi::CString;
use std::os::raw::{c_char, c_int, c_uchar};

#[repr(C)]
struct QRcode {
    version: c_int,
    width: c_int,
    data: *mut c_uchar,
}

const QR_ECLEVEL_M: c_int = 1;
const QR_MODE_8: c_int = 2;

#[link(name = "qrencode")]
extern "C" {
    fn QRcode_encodeString(
        string: *const c_char,
        version: c_int,
        level: c_int,
        hint: c_int,
        casesensitive: c_int,
    ) -> *mut QRcode;
    fn QRcode_free(qrcode: *mut QRcode);
}

fn main() {
    let text = CString::new("unsandbox-qr-ok").unwrap();
    let qr = unsafe { QRcode_encodeString(text.as_ptr(), 0, QR_ECLEVEL_M, QR_MODE_8, 1) };
    if qr.is_null() {
        eprintln!("QRcode_encodeString failed");
        std::process::exit(1);
    }
    let width = unsafe { (*qr).width };
    println!("QR:unsandbox-qr-ok:ROWS:{}", width);
    unsafe { QRcode_free(qr) };
}
