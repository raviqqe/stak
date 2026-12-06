use core::{
    error,
    fmt::{self, Display, Formatter},
};

/// An error.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LibcError {
    /// A read error.
    Read,
    /// A write error.
    Write,
    /// A stdin error.
    Stdin,
    /// A stdout error.
    Stdout,
    /// A stderr error.
    Stderr,
}

impl error::Error for LibcError {}

impl Display for LibcError {
    fn fmt(&self, formatter: &mut Formatter) -> fmt::Result {
        match self {
            Self::Read => write!(formatter, "failed to read"),
            Self::Write => write!(formatter, "failed to write"),
            Self::Stdin => write!(formatter, "failed to read stdin"),
            Self::Stdout => write!(formatter, "failed to write stdout"),
            Self::Stderr => write!(formatter, "failed to write stderr"),
        }
    }
}
