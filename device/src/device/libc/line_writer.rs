use super::Write;

const DEFAULT_BUFFER_SIZE: usize = 1 << 10;

/// A line-buffered writer.
///
/// Buffered bytes are written out when it is dropped.
#[derive(Debug)]
pub struct LineWriter<W: Write, const N: usize = DEFAULT_BUFFER_SIZE> {
    writer: W,
    buffer: [u8; N],
    length: usize,
}

impl<W: Write> LineWriter<W> {
    /// Creates a line-buffered writer.
    pub const fn new(writer: W) -> Self {
        Self::with_capacity(writer)
    }
}

impl<W: Write, const N: usize> LineWriter<W, N> {
    /// Creates a line-buffered writer with a buffer of a given size.
    pub const fn with_capacity(writer: W) -> Self {
        Self {
            writer,
            buffer: [0; N],
            length: 0,
        }
    }

    fn flush(&mut self) -> Result<(), W::Error> {
        while self.length > 0 {
            let count = self.writer.write(&self.buffer[..self.length])?;

            self.buffer.copy_within(count..self.length, 0);
            self.length -= count;
        }

        Ok(())
    }
}

impl<W: Write, const N: usize> Write for LineWriter<W, N> {
    type Error = W::Error;

    fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
        if self.length == N {
            self.flush()?;
        }

        let bytes = &bytes[..bytes.len().min(N - self.length)];
        let bytes = bytes
            .iter()
            .position(|&byte| byte == b'\n')
            .map_or(bytes, |index| &bytes[..=index]);

        self.buffer[self.length..self.length + bytes.len()].copy_from_slice(bytes);
        self.length += bytes.len();

        if bytes.ends_with(b"\n") {
            self.flush()?;
        }

        Ok(bytes.len())
    }
}

impl<W: Write, const N: usize> Drop for LineWriter<W, N> {
    fn drop(&mut self) {
        let _ = self.flush();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::BufferError;
    use alloc::{collections::VecDeque, vec, vec::Vec};
    use core::cell::RefCell;

    struct FakeWriter {
        results: RefCell<VecDeque<Result<usize, BufferError>>>,
        bytes: RefCell<Vec<u8>>,
    }

    impl FakeWriter {
        fn new(results: &[Result<usize, BufferError>]) -> Self {
            Self {
                results: RefCell::new(results.iter().cloned().collect()),
                bytes: RefCell::new(vec![]),
            }
        }

        fn bytes(&self) -> Vec<u8> {
            self.bytes.borrow().clone()
        }
    }

    impl Write for &FakeWriter {
        type Error = BufferError;

        fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
            let count = self
                .results
                .borrow_mut()
                .pop_front()
                .unwrap_or(Ok(bytes.len()))?;

            self.bytes.borrow_mut().extend(&bytes[..count]);

            Ok(count)
        }
    }

    #[test]
    fn write() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::new(&inner);

        assert_eq!(writer.write(b"foo"), Ok(3));
        assert_eq!(inner.bytes(), b"");
    }

    #[test]
    fn write_byte() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::new(&inner);

        assert_eq!(writer.write(b"f"), Ok(1));
        assert_eq!(writer.write(b"o"), Ok(1));
        assert_eq!(writer.write(b"\n"), Ok(1));
        assert_eq!(inner.bytes(), b"fo\n");
    }

    #[test]
    fn write_empty_bytes() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::new(&inner);

        assert_eq!(writer.write(b""), Ok(0));
        assert_eq!(inner.bytes(), b"");
    }

    #[test]
    fn write_line() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::new(&inner);

        assert_eq!(writer.write(b"foo\nbar"), Ok(4));
        assert_eq!(inner.bytes(), b"foo\n");
        assert_eq!(writer.write(b"bar"), Ok(3));
        assert_eq!(inner.bytes(), b"foo\n");
    }

    #[test]
    fn write_lines() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::new(&inner);

        writer.write_all(b"foo\n\nbar\nbaz").unwrap();

        assert_eq!(inner.bytes(), b"foo\n\nbar\n");
    }

    #[test]
    fn write_to_full_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<_, 3>::with_capacity(&inner);

        writer.write_all(b"foo").unwrap();

        assert_eq!(inner.bytes(), b"");

        writer.write_all(b"bar").unwrap();

        assert_eq!(inner.bytes(), b"foo");

        writer.write_all(b"baz").unwrap();

        assert_eq!(inner.bytes(), b"foobar");
    }

    #[test]
    fn write_more_than_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<_, 3>::with_capacity(&inner);

        assert_eq!(writer.write(b"foobar"), Ok(3));
        assert_eq!(inner.bytes(), b"");
        assert_eq!(writer.write(b"bar"), Ok(3));
        assert_eq!(inner.bytes(), b"foo");
    }

    #[test]
    fn write_newline_to_full_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<_, 3>::with_capacity(&inner);

        writer.write_all(b"foo").unwrap();

        assert_eq!(inner.bytes(), b"");

        writer.write_all(b"\n").unwrap();

        assert_eq!(inner.bytes(), b"foo\n");
    }

    #[test]
    fn write_line_to_full_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<_, 4>::with_capacity(&inner);

        writer.write_all(b"foo\nbar").unwrap();

        assert_eq!(inner.bytes(), b"foo\n");

        writer.write_all(b"\n").unwrap();

        assert_eq!(inner.bytes(), b"foo\nbar\n");
    }

    #[test]
    fn flush_on_drop() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::new(&inner);

        writer.write_all(b"foo\nbar").unwrap();
        drop(writer);

        assert_eq!(inner.bytes(), b"foo\nbar");
    }

    #[test]
    fn write_short() {
        let inner = FakeWriter::new(&[Ok(1), Ok(2), Ok(1)]);
        let mut writer = LineWriter::new(&inner);

        writer.write_all(b"foobar\n").unwrap();

        assert_eq!(inner.bytes(), b"foobar\n");
    }

    #[test]
    fn fail_to_write() {
        let inner = FakeWriter::new(&[Ok(2), Err(BufferError::Write)]);
        let mut writer = LineWriter::new(&inner);

        writer.write_all(b"foo").unwrap();

        assert_eq!(writer.write(b"\n"), Err(BufferError::Write));
        assert_eq!(inner.bytes(), b"fo");

        writer.write_all(b"bar\n").unwrap();

        assert_eq!(inner.bytes(), b"foo\nbar\n");
    }

    #[test]
    fn fail_to_write_to_full_buffer() {
        let inner = FakeWriter::new(&[Err(BufferError::Write)]);
        let mut writer = LineWriter::<_, 3>::with_capacity(&inner);

        writer.write_all(b"foo").unwrap();

        assert_eq!(writer.write(b"b"), Err(BufferError::Write));
        assert_eq!(inner.bytes(), b"");

        writer.write_all(b"bar").unwrap();

        assert_eq!(inner.bytes(), b"foo");

        drop(writer);

        assert_eq!(inner.bytes(), b"foobar");
    }

    #[test]
    fn ignore_error_on_drop() {
        let inner = FakeWriter::new(&[Ok(1), Err(BufferError::Write)]);
        let mut writer = LineWriter::new(&inner);

        writer.write_all(b"foo").unwrap();
        drop(writer);

        assert_eq!(inner.bytes(), b"f");
    }
}
