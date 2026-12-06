use super::{Read, Write, error::LibcError};
use crate::Device;
use winter_maybe_async::maybe_async;

/// A device composed of objects implementing `Read` and `Write` traits.
#[derive(Default)]
pub struct ReadWriteDevice<I: Read, O: Write, E: Write> {
    stdin: I,
    stdout: O,
    stderr: E,
}

impl<I: Read, O: Write, E: Write> ReadWriteDevice<I, O, E> {
    /// Creates a device.
    pub const fn new(stdin: I, stdout: O, stderr: E) -> Self {
        Self {
            stdin,
            stdout,
            stderr,
        }
    }

    /// Returns a stdin.
    pub const fn stdin(&self) -> &I {
        &self.stdin
    }

    /// Returns a stdout.
    pub const fn stdout(&self) -> &O {
        &self.stdout
    }

    /// Returns a stderr.
    pub const fn stderr(&self) -> &E {
        &self.stderr
    }
}

impl<I: Read, O: Write, E: Write> Device for ReadWriteDevice<I, O, E> {
    type Error = LibcError;

    #[maybe_async]
    fn read(&mut self) -> Result<Option<u8>, Self::Error> {
        let mut bytes = [0];

        Ok(
            if self.stdin.read(&mut bytes).map_err(|_| LibcError::Stdin)? == 1 {
                Some(bytes[0])
            } else {
                None
            },
        )
    }

    #[maybe_async]
    fn write(&mut self, byte: u8) -> Result<(), Self::Error> {
        self.stdout
            .write_all(&[byte])
            .map_err(|_| LibcError::Stdout)
    }

    #[maybe_async]
    fn write_error(&mut self, byte: u8) -> Result<(), Self::Error> {
        self.stderr
            .write_all(&[byte])
            .map_err(|_| LibcError::Stderr)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::libc::{Buffer, BufferMut};
    use stak_util::block_on;

    #[test]
    fn read() {
        let mut device = ReadWriteDevice::new(
            Buffer::new(&[&[1, 2, 3]]),
            BufferMut::new(&mut []),
            BufferMut::new(&mut []),
        );

        assert_eq!(block_on!(device.read()).unwrap(), Some(1));
        assert_eq!(block_on!(device.read()).unwrap(), Some(2));
        assert_eq!(block_on!(device.read()).unwrap(), Some(3));
        assert_eq!(block_on!(device.read()).unwrap(), None);
        assert_eq!(block_on!(device.read()).unwrap(), None);
    }

    #[test]
    fn write() {
        let mut bytes = [0; 3];
        let mut device = ReadWriteDevice::new(
            Buffer::new(&[]),
            BufferMut::new(&mut bytes),
            BufferMut::new(&mut []),
        );

        block_on!(device.write(1)).unwrap();
        block_on!(device.write(2)).unwrap();
        block_on!(device.write(3)).unwrap();

        assert_eq!(device.stdout().as_bytes(), [1, 2, 3]);
    }

    #[test]
    fn write_error() {
        let mut bytes = [0; 3];
        let mut device = ReadWriteDevice::new(
            Buffer::new(&[]),
            BufferMut::new(&mut []),
            BufferMut::new(&mut bytes),
        );

        block_on!(device.write_error(1)).unwrap();
        block_on!(device.write_error(2)).unwrap();
        block_on!(device.write_error(3)).unwrap();

        assert_eq!(device.stderr().as_bytes(), [1, 2, 3]);
    }

    #[test]
    fn fail_to_write() {
        let mut device = ReadWriteDevice::new(
            Buffer::new(&[]),
            BufferMut::new(&mut []),
            BufferMut::new(&mut []),
        );

        assert!(matches!(block_on!(device.write(1)), Err(LibcError::Stdout)));
        assert!(matches!(
            block_on!(device.write_error(1)),
            Err(LibcError::Stderr)
        ));
    }
}
