use core::error::Error;

/// A trait that writes bytes.
// TODO Replace this trait with `core::io::Write` when it is stabilized.
pub trait Write {
    /// An error.
    type Error: Error;

    /// Writes bytes in a buffer and returns the number of bytes written.
    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error>;
}

impl<T: Write> Write for &mut T {
    type Error = T::Error;

    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
        (**self).write(buffer)
    }
}

pub(super) fn write_all<E: Copy>(
    writer: &mut impl Write,
    mut buffer: &[u8],
    error: E,
) -> Result<(), E> {
    while !buffer.is_empty() {
        let count = writer.write(buffer).map_err(|_| error)?;

        if count == 0 {
            return Err(error);
        }

        buffer = &buffer[count..];
    }

    Ok(())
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

        fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
            self.buffer.write(&buffer[..buffer.len().min(self.size)])
        }
    }

    #[test]
    fn write_all_to_buffer() {
        let mut bytes = [0; 3];
        let mut writer = BufferMut::new(&mut bytes);

        assert_eq!(write_all(&mut writer, &[1, 2, 3], ()), Ok(()));
        assert_eq!(bytes, [1, 2, 3]);
    }

    #[test]
    fn write_all_in_chunks() {
        let mut bytes = [0; 5];
        let mut writer = ChunkWriter {
            buffer: BufferMut::new(&mut bytes),
            size: 2,
        };

        assert_eq!(write_all(&mut writer, &[1, 2, 3, 4, 5], ()), Ok(()));
        assert_eq!(bytes, [1, 2, 3, 4, 5]);
    }

    #[test]
    fn write_all_empty_bytes() {
        assert_eq!(write_all(&mut BufferMut::new(&mut []), &[], ()), Ok(()));
    }

    #[test]
    fn fail_to_write_all() {
        let mut bytes = [0; 2];
        let mut writer = BufferMut::new(&mut bytes);

        assert_eq!(write_all(&mut writer, &[1, 2, 3], ()), Err(()));
        assert_eq!(bytes, [1, 2]);
    }

    #[test]
    fn fail_to_write_all_without_progress() {
        let mut bytes = [0; 3];
        let mut writer = ChunkWriter {
            buffer: BufferMut::new(&mut bytes),
            size: 0,
        };

        assert_eq!(write_all(&mut writer, &[1, 2, 3], ()), Err(()));
        assert_eq!(bytes, [0, 0, 0]);
    }
}
