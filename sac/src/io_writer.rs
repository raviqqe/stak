use core::fmt;
use std::io::Write;

/// A formatting writer for an I/O writer.
// TODO Remove this when `core::io::Write` is stabilized.
#[derive(Debug)]
pub struct IoWriter<W: Write> {
    writer: W,
}

impl<W: Write> IoWriter<W> {
    /// Creates a formatting writer.
    pub const fn new(writer: W) -> Self {
        Self { writer }
    }
}

impl<W: Write> fmt::Write for IoWriter<W> {
    fn write_str(&mut self, string: &str) -> fmt::Result {
        self.writer
            .write_all(string.as_bytes())
            .map_err(|_| fmt::Error)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::vec::Vec;
    use core::fmt::Write as _;

    #[test]
    fn write_string() {
        let mut bytes = Vec::new();

        IoWriter::new(&mut bytes).write_str("foo").unwrap();

        assert_eq!(bytes, b"foo");
    }

    #[test]
    fn fail_to_write_string() {
        let mut bytes = [0; 2];

        assert_eq!(
            IoWriter::new(&mut bytes[..]).write_str("foo"),
            Err(fmt::Error)
        );
    }
}
