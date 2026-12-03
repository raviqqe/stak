use crate::options::OptionError;
use core::{
    error,
    fmt::{self, Display, Formatter},
};
use stak_r7rs::SmallError;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Error {
    MissingFile,
    Option(OptionError),
    Small(SmallError),
}

impl error::Error for Error {}

impl Display for Error {
    fn fmt(&self, formatter: &mut Formatter) -> fmt::Result {
        match self {
            Self::MissingFile => write!(formatter, "bytecode file missing"),
            Self::Option(error) => error.fmt(formatter),
            Self::Small(error) => error.fmt(formatter),
        }
    }
}

impl From<OptionError> for Error {
    fn from(error: OptionError) -> Self {
        Self::Option(error)
    }
}

impl From<SmallError> for Error {
    fn from(error: SmallError) -> Self {
        Self::Small(error)
    }
}

impl From<stak_vm::Error> for Error {
    fn from(error: stak_vm::Error) -> Self {
        Self::Small(error.into())
    }
}
