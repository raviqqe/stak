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

    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
        let count = buffer.len().min(self.data.len() - self.index);

        if count == 0 && !buffer.is_empty() {
            return Err(BufferError::Write);
        }

        self.data[self.index..self.index + count].copy_from_slice(&buffer[..count]);
        self.index += count;

        Ok(count)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn write() {
        let mut array = [0; 3];
        let mut buffer = BufferMut::new(&mut array);

        assert_eq!(buffer.write(&[1, 2, 3]), Ok(3));
        assert_eq!(buffer.write(&[4]), Err(BufferError::Write));
        assert_eq!(buffer.write(&[5]), Err(BufferError::Write));
        assert_eq!(array, [1, 2, 3]);
    }

    #[test]
    fn write_byte() {
        let mut array = [0; 3];
        let mut buffer = BufferMut::new(&mut array);

        assert_eq!(buffer.write(&[1]), Ok(1));
        assert_eq!(buffer.write(&[2]), Ok(1));
        assert_eq!(buffer.write(&[3]), Ok(1));
        assert_eq!(buffer.write(&[4]), Err(BufferError::Write));
        assert_eq!(buffer.write(&[5]), Err(BufferError::Write));
        assert_eq!(array, [1, 2, 3]);
    }

    #[test]
    fn write_partially() {
        let mut array = [0; 3];
        let mut buffer = BufferMut::new(&mut array);

        assert_eq!(buffer.write(&[1, 2]), Ok(2));
        assert_eq!(buffer.write(&[3, 4]), Ok(1));
        assert_eq!(buffer.write(&[4]), Err(BufferError::Write));
        assert_eq!(array, [1, 2, 3]);
    }

    #[test]
    fn write_empty_bytes() {
        let mut array = [0; 1];
        let mut buffer = BufferMut::new(&mut array);

        assert_eq!(buffer.write(&[]), Ok(0));
        assert_eq!(buffer.write(&[1]), Ok(1));
        assert_eq!(buffer.write(&[]), Ok(0));
        assert_eq!(array, [1]);
    }
}
