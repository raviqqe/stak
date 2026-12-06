use super::Read;

/// An immutable buffer.
#[derive(Debug)]
pub struct Buffer<'a> {
    data: &'a [&'a [u8]],
    buffer_index: usize,
    byte_index: usize,
}

impl<'a> Buffer<'a> {
    /// Creates an immutable buffer.
    pub const fn new(data: &'a [&'a [u8]]) -> Self {
        Self {
            data,
            buffer_index: 0,
            byte_index: 0,
        }
    }

    fn read_raw(&mut self) -> Option<u8> {
        let data = self.data.get(self.buffer_index)?;
        let Some(&byte) = data.get(self.byte_index) else {
            self.buffer_index += 1;
            self.byte_index = 0;

            return self.read_raw();
        };

        self.byte_index += 1;

        Some(byte)
    }
}

impl Read for Buffer<'_> {
    type Error = !;

    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, Self::Error> {
        Ok(buffer
            .iter_mut()
            .map_while(|target| self.read_raw().map(|byte| *target = byte))
            .count())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn read() {
        let mut buffer = Buffer::new(&[&[1, 2, 3]]);
        let mut bytes = [0; 3];

        assert_eq!(buffer.read(&mut bytes).unwrap(), 3);
        assert_eq!(bytes, [1, 2, 3]);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 0);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 0);
    }

    #[test]
    fn read_byte() {
        let mut buffer = Buffer::new(&[&[1, 2, 3]]);
        let mut bytes = [0];

        assert_eq!(buffer.read(&mut bytes).unwrap(), 1);
        assert_eq!(bytes, [1]);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 1);
        assert_eq!(bytes, [2]);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 1);
        assert_eq!(bytes, [3]);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 0);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 0);
    }

    #[test]
    fn read_many() {
        let mut buffer = Buffer::new(&[&[], &[1], &[2, 3], &[], &[4], &[5, 6]]);
        let mut bytes = [0; 4];

        assert_eq!(buffer.read(&mut bytes).unwrap(), 4);
        assert_eq!(bytes, [1, 2, 3, 4]);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 2);
        assert_eq!(bytes[..2], [5, 6]);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 0);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 0);
    }

    #[test]
    fn read_into_empty_buffer() {
        let mut buffer = Buffer::new(&[&[1]]);
        let mut bytes = [0];

        assert_eq!(buffer.read(&mut []).unwrap(), 0);
        assert_eq!(buffer.read(&mut bytes).unwrap(), 1);
        assert_eq!(bytes, [1]);
    }
}
