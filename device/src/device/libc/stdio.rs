use super::{Write, error::LibcError};
use core::fmt;
use rustix::{
    fd::BorrowedFd,
    io::{self, retry_on_intr},
};

macro_rules! fd {
    ($fd:ident) => {
        // SAFETY: We do not modify the file descriptor.
        #[allow(unused_unsafe)]
        unsafe {
            $fd()
        }
    };
}

pub(super) use fd;

pub(super) fn write(fd: BorrowedFd, bytes: &[u8], error: LibcError) -> Result<usize, LibcError> {
    retry_on_intr(|| io::write(fd, bytes))
        .ok()
        .filter(|&count| count > 0 || bytes.is_empty())
        .ok_or(error)
}

// TODO Implement `core::io::Write` instead when it is stabilized.
pub(super) fn write_string(writer: &mut impl Write, string: &str) -> fmt::Result {
    writer.write_all(string.as_bytes()).map_err(|_| fmt::Error)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::libc::BufferMut;

    #[test]
    fn write_string_to_buffer() {
        let mut buffer = [0; 3];

        write_string(&mut BufferMut::new(&mut buffer), "foo").unwrap();

        assert_eq!(&buffer, b"foo");
    }

    #[test]
    fn write_multi_byte_characters_to_buffer() {
        let mut buffer = [0; 6];

        write_string(&mut BufferMut::new(&mut buffer), "λ🙂").unwrap();

        assert_eq!(&buffer, "λ🙂".as_bytes());
    }

    #[test]
    fn write_too_long_string_to_buffer() {
        let mut buffer = [0; 2];

        assert_eq!(
            write_string(&mut BufferMut::new(&mut buffer), "foo"),
            Err(fmt::Error)
        );
        assert_eq!(&buffer, b"fo");
    }
}
