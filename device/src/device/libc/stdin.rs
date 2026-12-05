use super::{Read, buffered_reader::BufferedReader, error::LibcError, stdio::fd};
use rustix::{fd::BorrowedFd, stdio::stdin};

const STDIN_BUFFER_SIZE: usize = 1 << 13;

/// A buffered stdin.
#[derive(Debug)]
pub struct Stdin {
    reader: BufferedReader<STDIN_BUFFER_SIZE, BorrowedFd<'static>>,
}

impl Stdin {
    /// Creates a stdin.
    pub const fn new() -> Self {
        Self {
            reader: BufferedReader::new(fd!(stdin)),
        }
    }
}

impl Read for Stdin {
    type Error = LibcError;

    fn read(&mut self) -> Result<Option<u8>, Self::Error> {
        self.reader.read().map_err(|_| LibcError::Stdin)
    }
}

impl Default for Stdin {
    fn default() -> Self {
        Self::new()
    }
}
