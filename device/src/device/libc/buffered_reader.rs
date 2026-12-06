use super::Read;

const DEFAULT_BUFFER_SIZE: usize = 1 << 13;

/// A buffered reader.
#[derive(Debug)]
pub struct BufferedReader<R: Read, const N: usize = DEFAULT_BUFFER_SIZE> {
    reader: R,
    buffer: [u8; N],
    index: usize,
    length: usize,
}

impl<R: Read> BufferedReader<R> {
    /// Creates a buffered reader.
    pub const fn new(reader: R) -> Self {
        Self::with_capacity(reader)
    }
}

impl<R: Read, const N: usize> BufferedReader<R, N> {
    /// Creates a buffered reader with a buffer of a given size.
    pub const fn with_capacity(reader: R) -> Self {
        Self {
            reader,
            buffer: [0; N],
            index: 0,
            length: 0,
        }
    }
}

impl<R: Read, const N: usize> Read for BufferedReader<R, N> {
    type Error = R::Error;

    fn read(&mut self, bytes: &mut [u8]) -> Result<usize, Self::Error> {
        if self.index == self.length {
            self.length = self.reader.read(&mut self.buffer)?;
            self.index = 0;
        }

        let count = bytes.len().min(self.length - self.index);

        bytes[..count].copy_from_slice(&self.buffer[self.index..self.index + count]);
        self.index += count;

        Ok(count)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::BufferError;
    use alloc::collections::VecDeque;

    struct FakeReader<'a> {
        results: VecDeque<Result<&'a [u8], BufferError>>,
    }

    impl<'a> FakeReader<'a> {
        fn new(results: &[Result<&'a [u8], BufferError>]) -> Self {
            Self {
                results: results.iter().cloned().collect(),
            }
        }
    }

    impl Read for FakeReader<'_> {
        type Error = BufferError;

        fn read(&mut self, bytes: &mut [u8]) -> Result<usize, Self::Error> {
            let chunk = self.results.pop_front().unwrap_or(Ok(&[]))?;

            bytes[..chunk.len()].copy_from_slice(chunk);

            Ok(chunk.len())
        }
    }

    #[test]
    fn read() {
        let mut reader = BufferedReader::new(FakeReader::new(&[Ok(&[1, 2, 3])]));
        let mut bytes = [0; 3];

        assert_eq!(reader.read(&mut bytes), Ok(3));
        assert_eq!(bytes, [1, 2, 3]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn read_byte() {
        let mut reader = BufferedReader::new(FakeReader::new(&[Ok(&[1, 2, 3])]));
        let mut bytes = [0];

        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes, [1]);
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes, [2]);
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes, [3]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn read_partially() {
        let mut reader = BufferedReader::new(FakeReader::new(&[Ok(&[1, 2, 3])]));
        let mut bytes = [0; 2];

        assert_eq!(reader.read(&mut bytes), Ok(2));
        assert_eq!(bytes, [1, 2]);
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes[..1], [3]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn read_many() {
        let mut reader = BufferedReader::<_, 2>::with_capacity(FakeReader::new(&[
            Ok(&[1, 2]),
            Ok(&[3]),
            Ok(&[4, 5]),
        ]));
        let mut bytes = [0; 3];

        assert_eq!(reader.read(&mut bytes), Ok(2));
        assert_eq!(bytes[..2], [1, 2]);
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes[..1], [3]);
        assert_eq!(reader.read(&mut bytes), Ok(2));
        assert_eq!(bytes[..2], [4, 5]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn read_after_end() {
        let mut reader = BufferedReader::new(FakeReader::new(&[Ok(&[1]), Ok(&[]), Ok(&[2])]));
        let mut bytes = [0];

        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes, [1]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes, [2]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn fail_to_read() {
        let mut reader = BufferedReader::new(FakeReader::new(&[
            Ok(&[1, 2]),
            Err(BufferError::Read),
            Ok(&[3]),
        ]));
        let mut bytes = [0; 2];

        assert_eq!(reader.read(&mut bytes), Ok(2));
        assert_eq!(bytes, [1, 2]);
        assert_eq!(reader.read(&mut bytes), Err(BufferError::Read));
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes[..1], [3]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }
}
