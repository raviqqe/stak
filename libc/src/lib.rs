//! Utilities around `libc` for Stak Scheme.

#![no_std]

mod exit;
mod mmap;

pub use exit::exit;
pub use mmap::{Mmap, map_anonymous};

// No dependency links the C library on Linux where `rustix` makes raw system
// calls, and the `libc` crate does so on musl only as a dependency of `std`.
// The dynamic kind places it after the compiler built-ins, which need it.
#[cfg(target_os = "linux")]
#[link(name = "c", kind = "dylib")]
unsafe extern "C" {}
