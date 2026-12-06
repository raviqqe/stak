use super::{
    Write,
    error::LibcError,
    stdio::{fd, write_string},
};
use core::fmt;
use rustix::{io::write, stdio::stdout};

/// A stdout.
#[derive(Debug, Default)]
pub struct Stdout {}

impl Stdout {
    /// Creates a stdout.
    pub const fn new() -> Self {
        Self {}
    }
}

impl Write for Stdout {
    type Error = LibcError;

    fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
        write(fd!(stdout), bytes).map_err(|_| LibcError::Stdout)
    }
}

impl fmt::Write for Stdout {
    fn write_str(&mut self, string: &str) -> fmt::Result {
        write_string(self, string)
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
