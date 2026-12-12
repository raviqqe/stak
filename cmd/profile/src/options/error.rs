use core::{
    error,
    fmt::{self, Display, Formatter},
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum OptionError {
    Analysis,
    Argument,
    Command,
    HeapSize,
    MissingBytecodeFile,
    MissingProfileFile,
}

impl error::Error for OptionError {}

impl Display for OptionError {
    fn fmt(&self, formatter: &mut Formatter) -> fmt::Result {
        match self {
            Self::Analysis => write!(formatter, "invalid analysis"),
            Self::Argument => write!(formatter, "unexpected argument"),
            Self::Command => write!(formatter, "invalid command"),
            Self::HeapSize => write!(formatter, "invalid heap size"),
            Self::MissingBytecodeFile => write!(formatter, "bytecode file missing"),
            Self::MissingProfileFile => write!(formatter, "profile file missing"),
        }
    }
}
