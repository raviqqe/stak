//! Utilities around `libc` for Stak Scheme.

#![no_std]

mod exit;
#[cfg(unix)]
mod mmap;

pub use exit::exit;
#[cfg(unix)]
pub use mmap::Mmap;
