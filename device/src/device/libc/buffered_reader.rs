use super::{Read, error::LibcError, source::Source};

#[derive(Debug)]
pub struct BufferedReader<const N: usize, S: Source> {
    source: S,
    buffer: [u8; N],
    index: usize,
    length: usize,
}

impl<const N: usize, S: Source> BufferedReader<N, S> {
    pub const fn new(source: S) -> Self {
        Self {
            source,
            buffer: [0; N],
            index: 0,
            length: 0,
        }
    }
}

impl<const N: usize, S: Source> Read for BufferedReader<N, S> {
    type Error = LibcError;

    fn read(&mut self) -> Result<Option<u8>, Self::Error> {
        if self.index == self.length {
            self.length = self.source.read(&mut self.buffer)?;
            self.index = 0;
        }

        Ok(
            if let Some(&byte) = self.buffer[..self.length].get(self.index) {
                self.index += 1;

                Some(byte)
            } else {
                None
            },
        )
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::collections::VecDeque;

    struct FakeSource<'a> {
        results: VecDeque<Result<&'a [u8], LibcError>>,
    }

    impl<'a> FakeSource<'a> {
        fn new(results: &[Result<&'a [u8], LibcError>]) -> Self {
            Self {
                results: results.iter().copied().collect(),
            }
        }
    }

    impl Source for FakeSource<'_> {
        fn read(&mut self, buffer: &mut [u8]) -> Result<usize, LibcError> {
            let bytes = self.results.pop_front().unwrap_or(Ok(&[]))?;

            buffer[..bytes.len()].copy_from_slice(bytes);

            Ok(bytes.len())
        }
    }

    #[test]
    fn read() {
        let mut reader = BufferedReader::<4, _>::new(FakeSource::new(&[Ok(&[1, 2, 3])]));

        assert_eq!(reader.read(), Ok(Some(1)));
        assert_eq!(reader.read(), Ok(Some(2)));
        assert_eq!(reader.read(), Ok(Some(3)));
        assert_eq!(reader.read(), Ok(None));
        assert_eq!(reader.read(), Ok(None));
    }

    #[test]
    fn read_many() {
        let mut reader =
            BufferedReader::<2, _>::new(FakeSource::new(&[Ok(&[1, 2]), Ok(&[3]), Ok(&[4, 5])]));

        assert_eq!(reader.read(), Ok(Some(1)));
        assert_eq!(reader.read(), Ok(Some(2)));
        assert_eq!(reader.read(), Ok(Some(3)));
        assert_eq!(reader.read(), Ok(Some(4)));
        assert_eq!(reader.read(), Ok(Some(5)));
        assert_eq!(reader.read(), Ok(None));
    }

    #[test]
    fn read_after_end() {
        let mut reader =
            BufferedReader::<4, _>::new(FakeSource::new(&[Ok(&[1]), Ok(&[]), Ok(&[2])]));

        assert_eq!(reader.read(), Ok(Some(1)));
        assert_eq!(reader.read(), Ok(None));
        assert_eq!(reader.read(), Ok(Some(2)));
        assert_eq!(reader.read(), Ok(None));
    }

    #[test]
    fn fail_to_read() {
        let mut reader = BufferedReader::<4, _>::new(FakeSource::new(&[
            Ok(&[1, 2]),
            Err(LibcError::Read),
            Ok(&[3]),
        ]));

        assert_eq!(reader.read(), Ok(Some(1)));
        assert_eq!(reader.read(), Ok(Some(2)));
        assert_eq!(reader.read(), Err(LibcError::Read));
        assert_eq!(reader.read(), Ok(Some(3)));
        assert_eq!(reader.read(), Ok(None));
    }
}
