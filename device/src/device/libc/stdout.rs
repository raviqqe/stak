use super::{
    Write,
    error::LibcError,
    line_writer::LineWriter,
    utility::{fd, implement_format_write, implement_write},
};
use core::fmt;
use rustix::{
    io::{retry_on_intr, write},
    stdio::stdout,
};

const STDOUT_BUFFER_SIZE: usize = 1 << 10;

/// A line-buffered stdout.
///
/// Buffered bytes are written out when it is dropped.
#[derive(Debug)]
pub struct Stdout {
    writer: LineWriter<STDOUT_BUFFER_SIZE, RawStdout>,
}

impl Stdout {
    /// Creates a stdout.
    pub const fn new() -> Self {
        Self {
            writer: LineWriter::new(RawStdout {}),
        }
    }
}

impl Write for Stdout {
    type Error = LibcError;

    fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
        self.writer.write(bytes)
    }
}

implement_format_write!(Stdout);

impl Default for Stdout {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug)]
struct RawStdout {}

implement_write!(RawStdout, stdout, Stdout);

#[cfg(test)]
mod tests {
    use super::*;
    use core::fmt::Write as _;

    #[test]
    fn write_to_stdout() {
        Stdout::new().write(&[42]).unwrap();
    }

    #[test]
    fn write_string_to_stdout() {
        write!(Stdout::new(), "foo").unwrap();
    }
}
