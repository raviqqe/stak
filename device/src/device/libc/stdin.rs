use super::{Read, buffered_reader::BufferedReader, error::LibcError, stdio::fd};
use rustix::{
    io::{self, retry_on_intr},
    stdio::stdin,
};

const STDIN_BUFFER_SIZE: usize = 1 << 13;

/// A buffered stdin.
#[derive(Debug)]
pub struct Stdin {
    reader: BufferedReader<STDIN_BUFFER_SIZE, RawStdin>,
}

impl Stdin {
    /// Creates a stdin.
    pub const fn new() -> Self {
        Self {
            reader: BufferedReader::new(RawStdin {}),
        }
    }
}

impl Read for Stdin {
    type Error = LibcError;

    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, Self::Error> {
        self.reader.read(buffer)
    }
}

impl Default for Stdin {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug)]
struct RawStdin {}

impl Read for RawStdin {
    type Error = LibcError;

    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, Self::Error> {
        retry_on_intr(|| io::read(fd!(stdin), &mut *buffer)).map_err(|_| LibcError::Stdin)
    }
}
