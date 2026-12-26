//! Bytecode compression.

#![no_std]

#[cfg(test)]
extern crate alloc;
#[cfg(test)]
extern crate std;

mod huffman;
mod lzss;

pub use self::{
    huffman::Huffman,
    lzss::{Lzss, MAX_LENGTH, MAX_WINDOW_SIZE},
};
