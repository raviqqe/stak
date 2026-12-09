use core::{
    error,
    fmt::{self, Display, Formatter, Write},
};
use stak_vm::Exception;

/// An error of primitives.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum Error {
    /// A device error.
    Device(stak_device::PrimitiveError),
    /// A file error.
    File(stak_file::PrimitiveError),
    /// A halt of a virtual machine.
    Halt(u8),
    /// A time error.
    Time(stak_time::PrimitiveError),
    /// A virtual machine error.
    Vm(stak_vm::Error),
}

impl Exception for Error {
    fn is_critical(&self) -> bool {
        match self {
            Self::Device(error) => error.is_critical(),
            Self::File(error) => error.is_critical(),
            Self::Halt(_) => true,
            Self::Time(error) => error.is_critical(),
            Self::Vm(error) => error.is_critical(),
        }
    }
}

impl error::Error for Error {}

impl Display for Error {
    fn fmt(&self, formatter: &mut Formatter) -> fmt::Result {
        match self {
            Self::Device(error) => write!(formatter, "{error}"),
            Self::File(error) => write!(formatter, "{error}"),
            Self::Halt(code) => {
                write!(formatter, "halt ")?;

                // The integer formatter of the core library costs more code.
                write_decimal(formatter, *code)
            }
            Self::Time(error) => write!(formatter, "{error}"),
            Self::Vm(error) => write!(formatter, "{error}"),
        }
    }
}

impl From<stak_vm::Error> for Error {
    fn from(error: stak_vm::Error) -> Self {
        Self::Vm(error)
    }
}

impl From<stak_device::PrimitiveError> for Error {
    fn from(error: stak_device::PrimitiveError) -> Self {
        Self::Device(error)
    }
}

impl From<stak_file::PrimitiveError> for Error {
    fn from(error: stak_file::PrimitiveError) -> Self {
        Self::File(error)
    }
}

impl From<stak_time::PrimitiveError> for Error {
    fn from(error: stak_time::PrimitiveError) -> Self {
        Self::Time(error)
    }
}

fn write_decimal(formatter: &mut Formatter, number: u8) -> fmt::Result {
    if number >= 10 {
        write_decimal(formatter, number / 10)?;
    }

    formatter.write_char((b'0' + number % 10).into())
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::format;

    #[test]
    fn format_halt() {
        assert_eq!(format!("{}", Error::Halt(0)), "halt 0");
        assert_eq!(format!("{}", Error::Halt(9)), "halt 9");
        assert_eq!(format!("{}", Error::Halt(10)), "halt 10");
        assert_eq!(format!("{}", Error::Halt(99)), "halt 99");
        assert_eq!(format!("{}", Error::Halt(100)), "halt 100");
        assert_eq!(format!("{}", Error::Halt(255)), "halt 255");
    }
}
