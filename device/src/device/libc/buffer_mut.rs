use super::Write;
use crate::BufferError;

/// A mutable buffer.
#[derive(Debug)]
pub struct BufferMut<'a> {
    data: &'a mut [u8],
    index: usize,
}

impl<'a> BufferMut<'a> {
    /// Creates a mutable buffer.
    pub const fn new(data: &'a mut [u8]) -> Self {
        Self { data, index: 0 }
    }

    /// Returns bytes.
    pub fn as_bytes(&self) -> &[u8] {
        &self.data[..self.index]
    }
}

impl Write for BufferMut<'_> {
    type Error = BufferError;

    fn write(&mut self, byte: u8) -> Result<(), BufferError> {
        *self.data.get_mut(self.index).ok_or(BufferError::Write)? = byte;

        self.index += 1;

        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn write() {
        let mut array = [0; 3];
        let mut buffer = BufferMut::new(&mut array);

        assert_eq!(buffer.write(1), Ok(()));
        assert_eq!(buffer.write(2), Ok(()));
        assert_eq!(buffer.write(3), Ok(()));
        assert_eq!(buffer.write(4), Err(BufferError::Write));
        assert_eq!(buffer.write(5), Err(BufferError::Write));
        assert_eq!(array, [1, 2, 3]);
    }
}
