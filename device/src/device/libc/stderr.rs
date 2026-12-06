use super::{
    Write,
    error::LibcError,
    utility::{fd, implement_format_write, implement_write},
};
use core::fmt;
use rustix::{
    io::{retry_on_intr, write},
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

implement_write!(Stderr, stderr, Stderr);
implement_format_write!(Stderr);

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
