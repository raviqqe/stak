use core::error::Error;

/// A trait that writes bytes.
// TODO Replace this trait with `core::io::Write` when it is stabilized.
pub trait Write {
    /// An error.
    type Error: Error;

    /// Writes bytes and returns the number of bytes written.
    ///
    /// The number is zero only if no bytes are given.
    fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error>;

    /// Writes all bytes.
    fn write_all(&mut self, mut bytes: &[u8]) -> Result<(), Self::Error> {
        while !bytes.is_empty() {
            bytes = &bytes[self.write(bytes)?..];
        }

        Ok(())
    }
}

impl<T: Write> Write for &mut T {
    type Error = T::Error;

    fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
        (**self).write(bytes)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{BufferError, libc::BufferMut};

    struct ChunkWriter<'a> {
        buffer: BufferMut<'a>,
        size: usize,
    }

    impl Write for ChunkWriter<'_> {
        type Error = BufferError;

        fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
            self.buffer.write(&bytes[..bytes.len().min(self.size)])
        }
    }

    #[test]
    fn write_all_to_buffer() {
        let mut bytes = [0; 3];
        let mut writer = BufferMut::new(&mut bytes);

        assert_eq!(writer.write_all(&[1, 2, 3]), Ok(()));
        assert_eq!(bytes, [1, 2, 3]);
    }

    #[test]
    fn write_all_in_chunks() {
        let mut bytes = [0; 5];
        let mut writer = ChunkWriter {
            buffer: BufferMut::new(&mut bytes),
            size: 2,
        };

        assert_eq!(writer.write_all(&[1, 2, 3, 4, 5]), Ok(()));
        assert_eq!(bytes, [1, 2, 3, 4, 5]);
    }

    #[test]
    fn write_all_empty_bytes() {
        assert_eq!(BufferMut::new(&mut []).write_all(&[]), Ok(()));
    }

    #[test]
    fn fail_to_write_all() {
        let mut bytes = [0; 2];
        let mut writer = BufferMut::new(&mut bytes);

        assert_eq!(writer.write_all(&[1, 2, 3]), Err(BufferError::Write));
        assert_eq!(bytes, [1, 2]);
    }
}
