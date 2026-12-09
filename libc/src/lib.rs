//! Utilities around `libc` for Stak Scheme.

#![no_std]

mod exit;
mod mmap;

pub use exit::exit;
pub use mmap::{Mmap, map_anonymous};
