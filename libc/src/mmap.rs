use core::{alloc::Layout, ffi::CStr, ops::Deref, ptr::null_mut, slice};
use rustix::{
    fs::{self, Mode, OFlags},
    io::{self, Errno},
    mm::{MapFlags, ProtFlags, mmap, mmap_anonymous, munmap},
};

/// A mmap.
pub struct Mmap {
    ptr: *mut u8,
    len: usize,
}

impl Mmap {
    /// Creates a mmap opening a file at a path.
    pub fn new(path: &CStr) -> io::Result<Self> {
        let len = fs::stat(path)?.st_size as _;
        // spell-checker: disable-next-line
        let descriptor = fs::open(path, OFlags::RDONLY, Mode::RUSR)?;

        Ok(Self {
            // SAFETY: The passed pointer is null.
            ptr: unsafe {
                mmap(
                    null_mut(),
                    len,
                    ProtFlags::READ,
                    MapFlags::PRIVATE,
                    descriptor,
                    0,
                )?
            } as _,
            len,
        })
    }
}

impl Deref for Mmap {
    type Target = [u8];

    fn deref(&self) -> &Self::Target {
        // SAFETY: `self.ptr` is guaranteed to have the length of `self.len`.
        unsafe { slice::from_raw_parts(self.ptr, self.len) }
    }
}

impl Drop for Mmap {
    fn drop(&mut self) {
        // SAFETY: We ensure that the `mmap` call succeeds.
        unsafe { munmap(self.ptr as _, self.len).unwrap() }
    }
}

/// Maps zeroed anonymous memory that is never unmapped.
///
/// # Safety
///
/// Zeroed memory should be valid as values of the element type. The alignment
/// of the element type should not exceed the page size.
pub unsafe fn map_anonymous<T: 'static>(len: usize) -> io::Result<&'static mut [T]> {
    Ok(
        // SAFETY: The passed pointer is null. The mapping is as large as the
        // layout, aligned to a page, zeroed, and never unmapped.
        unsafe {
            slice::from_raw_parts_mut(
                mmap_anonymous(
                    null_mut(),
                    // spell-checker: disable-next-line
                    Layout::array::<T>(len).map_err(|_| Errno::NOMEM)?.size(),
                    ProtFlags::READ | ProtFlags::WRITE,
                    MapFlags::PRIVATE,
                )? as _,
                len,
            )
        },
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn read_file() {
        Mmap::new(c"src/lib.rs").unwrap();
    }

    #[test]
    fn map_zeroed_memory() {
        // SAFETY: Zeroed integers are valid.
        assert_eq!(unsafe { map_anonymous::<u64>(42) }.unwrap(), [0; 42]);
    }

    #[test]
    fn map_writable_memory() {
        // SAFETY: Zeroed integers are valid.
        let memory = unsafe { map_anonymous::<u64>(42) }.unwrap();

        memory.fill(42);

        assert_eq!(memory, [42; 42]);
    }

    #[test]
    fn fail_to_map_no_memory() {
        assert_eq!(
            // SAFETY: Zeroed integers are valid.
            unsafe { map_anonymous::<u64>(0) },
            // spell-checker: disable-next-line
            Err(Errno::INVAL)
        );
    }

    #[test]
    fn fail_to_map_too_large_memory() {
        assert_eq!(
            // SAFETY: Zeroed integers are valid.
            unsafe { map_anonymous::<u64>(usize::MAX) },
            // spell-checker: disable-next-line
            Err(Errno::NOMEM)
        );
    }
}
