use super::{
    Write,
    error::LibcError,
    utility::{fd, impl_write},
};
use core::fmt;
use rustix::{
    io::{retry_on_intr, write},
    stdio::stdout,
};

/// A stdout.
#[derive(Debug, Default)]
pub struct Stdout {}

impl Stdout {
    /// Creates a stdout.
    pub const fn new() -> Self {
        Self {}
    }
}

impl_write!(Stdout, stdout);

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
