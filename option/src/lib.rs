//! A command line option parser for Stak Scheme.

#![no_std]

#[cfg(test)]
extern crate alloc;

mod decode;
mod parser;

pub use decode::decode_arguments;
pub use parser::Parser;
