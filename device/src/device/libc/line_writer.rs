use super::Write;

#[derive(Debug)]
pub struct LineWriter<const N: usize, W: Write> {
    writer: W,
    buffer: [u8; N],
    length: usize,
}

impl<const N: usize, W: Write> LineWriter<N, W> {
    pub const fn new(writer: W) -> Self {
        Self {
            writer,
            buffer: [0; N],
            length: 0,
        }
    }

    fn flush(&mut self) -> Result<(), W::Error> {
        while self.length > 0 {
            let count = self.writer.write(&self.buffer[..self.length])?;

            if count == 0 {
                break;
            }

            self.buffer.copy_within(count..self.length, 0);
            self.length -= count;
        }

        Ok(())
    }
}

impl<const N: usize, W: Write> Write for LineWriter<N, W> {
    type Error = W::Error;

    fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
        if self.length == N {
            self.flush()?;
        }

        let buffer = &buffer[..buffer.len().min(N - self.length)];
        let buffer = buffer
            .iter()
            .position(|&byte| byte == b'\n')
            .map_or(buffer, |index| &buffer[..=index]);

        self.buffer[self.length..self.length + buffer.len()].copy_from_slice(buffer);
        self.length += buffer.len();

        if buffer.ends_with(b"\n") {
            self.flush()?;
        }

        Ok(buffer.len())
    }
}

impl<const N: usize, W: Write> Drop for LineWriter<N, W> {
    fn drop(&mut self) {
        let _ = self.flush();
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{BufferError, libc::write::write_all};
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

        fn write(&mut self, buffer: &[u8]) -> Result<usize, Self::Error> {
            let count = self
                .results
                .borrow_mut()
                .pop_front()
                .unwrap_or(Ok(buffer.len()))?;

            self.bytes.borrow_mut().extend(&buffer[..count]);

            Ok(count)
        }
    }

    fn write_bytes<const N: usize>(writer: &mut LineWriter<N, &FakeWriter>, bytes: &[u8]) {
        write_all(writer, bytes, ()).unwrap();
    }

    #[test]
    fn write() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<4, _>::new(&inner);

        assert_eq!(writer.write(b"foo"), Ok(3));
        assert_eq!(inner.bytes(), b"");
    }

    #[test]
    fn write_byte() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<4, _>::new(&inner);

        assert_eq!(writer.write(b"f"), Ok(1));
        assert_eq!(writer.write(b"o"), Ok(1));
        assert_eq!(writer.write(b"\n"), Ok(1));
        assert_eq!(inner.bytes(), b"fo\n");
    }

    #[test]
    fn write_empty_bytes() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<4, _>::new(&inner);

        assert_eq!(writer.write(b""), Ok(0));
        assert_eq!(inner.bytes(), b"");
    }

    #[test]
    fn write_line() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<8, _>::new(&inner);

        assert_eq!(writer.write(b"foo\nbar"), Ok(4));
        assert_eq!(inner.bytes(), b"foo\n");
        assert_eq!(writer.write(b"bar"), Ok(3));
        assert_eq!(inner.bytes(), b"foo\n");
    }

    #[test]
    fn write_lines() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<8, _>::new(&inner);

        write_bytes(&mut writer, b"foo\n\nbar\nbaz");

        assert_eq!(inner.bytes(), b"foo\n\nbar\n");
    }

    #[test]
    fn write_to_full_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<3, _>::new(&inner);

        write_bytes(&mut writer, b"foo");

        assert_eq!(inner.bytes(), b"");

        write_bytes(&mut writer, b"bar");

        assert_eq!(inner.bytes(), b"foo");

        write_bytes(&mut writer, b"baz");

        assert_eq!(inner.bytes(), b"foobar");
    }

    #[test]
    fn write_more_than_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<3, _>::new(&inner);

        assert_eq!(writer.write(b"foobar"), Ok(3));
        assert_eq!(inner.bytes(), b"");

        write_bytes(&mut writer, b"barbaz");

        assert_eq!(inner.bytes(), b"foobar");
    }

    #[test]
    fn write_newline_to_full_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<3, _>::new(&inner);

        write_bytes(&mut writer, b"foo");

        assert_eq!(inner.bytes(), b"");

        write_bytes(&mut writer, b"\n");

        assert_eq!(inner.bytes(), b"foo\n");
    }

    #[test]
    fn write_line_to_full_buffer() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<4, _>::new(&inner);

        write_bytes(&mut writer, b"foo\nbar");

        assert_eq!(inner.bytes(), b"foo\n");

        write_bytes(&mut writer, b"\n");

        assert_eq!(inner.bytes(), b"foo\nbar\n");
    }

    #[test]
    fn flush_on_drop() {
        let inner = FakeWriter::new(&[]);
        let mut writer = LineWriter::<8, _>::new(&inner);

        write_bytes(&mut writer, b"foo\nbar");
        drop(writer);

        assert_eq!(inner.bytes(), b"foo\nbar");
    }

    #[test]
    fn write_short() {
        let inner = FakeWriter::new(&[Ok(1), Ok(2), Ok(1)]);
        let mut writer = LineWriter::<8, _>::new(&inner);

        write_bytes(&mut writer, b"foobar\n");

        assert_eq!(inner.bytes(), b"foobar\n");
    }

    #[test]
    fn write_zero() {
        let inner = FakeWriter::new(&[Ok(2), Ok(0)]);
        let mut writer = LineWriter::<4, _>::new(&inner);

        write_bytes(&mut writer, b"foo");

        assert_eq!(writer.write(b"\n"), Ok(1));
        assert_eq!(inner.bytes(), b"fo");

        drop(writer);

        assert_eq!(inner.bytes(), b"foo\n");
    }

    #[test]
    fn write_zero_to_full_buffer() {
        let inner = FakeWriter::new(&[Ok(0), Ok(0)]);
        let mut writer = LineWriter::<3, _>::new(&inner);

        write_bytes(&mut writer, b"foo");

        assert_eq!(writer.write(b"bar"), Ok(0));
        assert_eq!(writer.write(b"bar"), Ok(0));
        assert_eq!(inner.bytes(), b"");

        write_bytes(&mut writer, b"bar");

        assert_eq!(inner.bytes(), b"foo");
    }

    #[test]
    fn fail_to_write() {
        let inner = FakeWriter::new(&[Ok(2), Err(BufferError::Write)]);
        let mut writer = LineWriter::<8, _>::new(&inner);

        write_bytes(&mut writer, b"foo");

        assert_eq!(writer.write(b"\n"), Err(BufferError::Write));
        assert_eq!(inner.bytes(), b"fo");

        write_bytes(&mut writer, b"bar\n");

        assert_eq!(inner.bytes(), b"foo\nbar\n");
    }

    #[test]
    fn fail_to_write_to_full_buffer() {
        let inner = FakeWriter::new(&[Err(BufferError::Write)]);
        let mut writer = LineWriter::<3, _>::new(&inner);

        write_bytes(&mut writer, b"foo");

        assert_eq!(writer.write(b"b"), Err(BufferError::Write));
        assert_eq!(inner.bytes(), b"");

        write_bytes(&mut writer, b"bar");

        assert_eq!(inner.bytes(), b"foo");

        drop(writer);

        assert_eq!(inner.bytes(), b"foobar");
    }

    #[test]
    fn ignore_error_on_drop() {
        let inner = FakeWriter::new(&[Ok(1), Err(BufferError::Write)]);
        let mut writer = LineWriter::<4, _>::new(&inner);

        write_bytes(&mut writer, b"foo");
        drop(writer);

        assert_eq!(inner.bytes(), b"f");
    }
}
