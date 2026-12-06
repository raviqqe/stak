pub(super) const DEFAULT_BUFFER_SIZE: usize = 1 << 10;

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

macro_rules! impl_write {
    ($type:ident, $fd:ident) => {
        impl Write for $type {
            type Error = LibcError;

            fn write(&mut self, bytes: &[u8]) -> Result<usize, Self::Error> {
                retry_on_intr(|| write(fd!($fd), bytes))
                    .ok()
                    .filter(|&count| count > 0 || bytes.is_empty())
                    .ok_or(LibcError::$type)
            }
        }

        // TODO Implement `core::io::Write` instead when it is stabilized.
        impl fmt::Write for $type {
            fn write_str(&mut self, string: &str) -> fmt::Result {
                self.write_all(string.as_bytes()).map_err(|_| fmt::Error)
            }
        }
    };
}

pub(super) use impl_write;
