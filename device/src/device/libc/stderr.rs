use super::{
    Write,
    error::LibcError,
    stdio::{fd, write_string},
};
use core::fmt;
use rustix::{
    io::{self, retry_on_intr},
    stdio::stderr,
};

/// A stderr.
#[derive(Debug, Default)]
pub struct Stderr {}

impl Stderr {
    /// Creates a stderr.
    pub const fn new() -> Self {
        Self {}
    }
}

impl Write for Stderr {
    type Error = LibcError;

    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
        retry_on_intr(|| io::write(fd!(stderr), buffer)).map_err(|_| LibcError::Stderr)
    }
}

impl fmt::Write for Stderr {
    fn write_str(&mut self, string: &str) -> fmt::Result {
        write_string(self, string)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::fmt::Write as _;

    #[test]
    fn write_to_stderr() {
        Stderr::new().write(&[42]).unwrap();
    }

    #[test]
    fn write_string_to_stderr() {
        write!(Stderr::new(), "foo").unwrap();
    }
}
