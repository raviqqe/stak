use super::{
    Write,
    error::LibcError,
    utility::{fd, impl_format_write, impl_write},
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

impl_write!(Stderr, stderr, Stderr);
impl_format_write!(Stderr);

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
