use super::{
    Write,
    error::LibcError,
    line_writer::LineWriter,
    stdio::{fd, write_string},
};
use core::fmt;
use rustix::{fd::BorrowedFd, stdio::stdout};

const STDOUT_BUFFER_SIZE: usize = 1 << 10;

/// A line-buffered stdout.
///
/// Buffered bytes are written out when it is dropped.
#[derive(Debug)]
pub struct Stdout {
    writer: LineWriter<STDOUT_BUFFER_SIZE, BorrowedFd<'static>>,
}

impl Stdout {
    /// Creates a stdout.
    pub const fn new() -> Self {
        Self {
            writer: LineWriter::new(fd!(stdout)),
        }
    }
}

impl Write for Stdout {
    type Error = LibcError;

    fn write(&mut self, byte: u8) -> Result<(), Self::Error> {
        self.writer.write(byte).map_err(|_| LibcError::Stdout)
    }
}

impl fmt::Write for Stdout {
    fn write_str(&mut self, string: &str) -> fmt::Result {
        write_string(self, string)
    }
}

impl Default for Stdout {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::fmt::Write as _;

    #[test]
    fn write_to_stdout() {
        Stdout::new().write(42).unwrap();
    }

    #[test]
    fn write_string_to_stdout() {
        write!(Stdout::new(), "foo").unwrap();
    }
}
