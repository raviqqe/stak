use super::error::LibcError;
use rustix::{
    fd::BorrowedFd,
    io::{self, retry_on_intr},
};

pub trait Source {
    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, LibcError>;
}

impl Source for BorrowedFd<'_> {
    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, LibcError> {
        retry_on_intr(|| io::read(*self, &mut *buffer)).map_err(|_| LibcError::Read)
    }
}
