use super::Read;

#[derive(Debug)]
pub struct BufferedReader<const N: usize, R: Read> {
    reader: R,
    buffer: [u8; N],
    index: usize,
    length: usize,
}

impl<const N: usize, R: Read> BufferedReader<N, R> {
    pub const fn new(reader: R) -> Self {
        Self {
            reader,
            buffer: [0; N],
            index: 0,
            length: 0,
        }
    }
}

impl<const N: usize, R: Read> Read for BufferedReader<N, R> {
    type Error = R::Error;

    fn read(&mut self, buffer: &mut [u8]) -> Result<usize, Self::Error> {
        if self.index == self.length {
            self.length = self.reader.read(&mut self.buffer)?;
            self.index = 0;
        }

        let count = buffer.len().min(self.length - self.index);

        buffer[..count].copy_from_slice(&self.buffer[self.index..self.index + count]);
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

        fn read(&mut self, buffer: &mut [u8]) -> Result<usize, Self::Error> {
            let bytes = self.results.pop_front().unwrap_or(Ok(&[]))?;

            buffer[..bytes.len()].copy_from_slice(bytes);

            Ok(bytes.len())
        }
    }

    #[test]
    fn read() {
        let mut reader = BufferedReader::<4, _>::new(FakeReader::new(&[Ok(&[1, 2, 3])]));
        let mut bytes = [0; 3];

        assert_eq!(reader.read(&mut bytes), Ok(3));
        assert_eq!(bytes, [1, 2, 3]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn read_byte() {
        let mut reader = BufferedReader::<4, _>::new(FakeReader::new(&[Ok(&[1, 2, 3])]));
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
        let mut reader = BufferedReader::<4, _>::new(FakeReader::new(&[Ok(&[1, 2, 3])]));
        let mut bytes = [0; 2];

        assert_eq!(reader.read(&mut bytes), Ok(2));
        assert_eq!(bytes, [1, 2]);
        assert_eq!(reader.read(&mut bytes), Ok(1));
        assert_eq!(bytes[..1], [3]);
        assert_eq!(reader.read(&mut bytes), Ok(0));
    }

    #[test]
    fn read_many() {
        let mut reader =
            BufferedReader::<2, _>::new(FakeReader::new(&[Ok(&[1, 2]), Ok(&[3]), Ok(&[4, 5])]));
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
        let mut reader =
            BufferedReader::<4, _>::new(FakeReader::new(&[Ok(&[1]), Ok(&[]), Ok(&[2])]));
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
        let mut reader = BufferedReader::<4, _>::new(FakeReader::new(&[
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
