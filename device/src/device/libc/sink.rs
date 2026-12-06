use super::error::LibcError;
use rustix::{
    fd::BorrowedFd,
    io::{self, retry_on_intr},
};

pub trait Sink {
    fn write(&mut self, buffer: &[u8]) -> Result<usize, LibcError>;
}

impl Sink for BorrowedFd<'_> {
    fn write(&mut self, buffer: &[u8]) -> Result<usize, LibcError> {
        retry_on_intr(|| io::write(*self, buffer)).map_err(|_| LibcError::Write)
    }
}
