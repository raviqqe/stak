use core::error::Error;

/// A trait that reads bytes.
pub trait Read {
    /// An error.
    type Error: Error;

    /// Reads bytes and returns the number of bytes read.
    fn read(&mut self, bytes: &mut [u8]) -> Result<usize, Self::Error>;
}

impl<T: Read> Read for &mut T {
    type Error = T::Error;

    fn read(&mut self, bytes: &mut [u8]) -> Result<usize, Self::Error> {
        (**self).read(bytes)
    }
}
