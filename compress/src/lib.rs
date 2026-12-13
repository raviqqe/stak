//! LZSS compression.

#![no_std]

#[cfg(test)]
extern crate alloc;
#[cfg(test)]
extern crate std;

mod lzss;

pub use self::lzss::{Lzss, MAX_LENGTH, MAX_WINDOW_SIZE};
