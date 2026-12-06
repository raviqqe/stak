use super::{Read, error::LibcError, utility::fd};
use rustix::{
    io::{read, retry_on_intr},
    stdio::stdin,
};

/// A stdin.
#[derive(Debug, Default)]
pub struct Stdin {}

impl Stdin {
    /// Creates a stdin.
    pub const fn new() -> Self {
        Self {}
    }
}

impl Read for Stdin {
    type Error = LibcError;

    fn read(&mut self, bytes: &mut [u8]) -> Result<usize, Self::Error> {
        retry_on_intr(|| read(fd!(stdin), &mut *bytes)).map_err(|_| LibcError::Stdin)
    }
}
