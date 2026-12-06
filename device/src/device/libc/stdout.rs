use super::{
    Write,
    error::LibcError,
    line_writer::LineWriter,
    stdio::{fd, write_string},
};
use core::fmt;
use rustix::{
    io::{self, retry_on_intr},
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

    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
        self.writer.write(buffer)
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

#[derive(Debug)]
struct RawStdout {}

impl Write for RawStdout {
    type Error = LibcError;

    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
        retry_on_intr(|| io::write(fd!(stdout), buffer)).map_err(|_| LibcError::Stdout)
    }
}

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
