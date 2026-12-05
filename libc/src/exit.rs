use core::ffi::c_int;

/// Exits a process with a status after running exit handlers.
pub fn exit(status: c_int) -> ! {
    unsafe extern "C" {
        fn exit(status: c_int) -> !;
    }

    // SAFETY: Stak Scheme never calls this function concurrently or in exit
    // handlers.
    unsafe { exit(status) }
}
