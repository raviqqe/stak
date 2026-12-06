use super::{Read, error::LibcError, stdio::fd};
use rustix::{io, stdio::stdin};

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

    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, Self::Error> {
        io::read(fd!(stdin), buffer).map_err(|_| LibcError::Stdin)
    }
}
