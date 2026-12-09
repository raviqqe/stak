use super::{FileDescriptor, FileError, FileSystem, utility::decode_path};
use core::ffi::CStr;
use heapless::{CString, index_map::FnvIndexMap};
use rustix::{
    fd::{AsFd, BorrowedFd, OwnedFd},
    fs::{self, Access, Mode, OFlags},
    io,
};
use stak_vm::{Heap, Memory, Value};

const PATH_SIZE: usize = 256;
const DEFAULT_FILE_CAPACITY: usize = 256;

/// A file system based on the libc API.
#[derive(Debug, Default)]
pub struct LibcFileSystem<const N: usize = DEFAULT_FILE_CAPACITY> {
    descriptor: FileDescriptor,
    files: FnvIndexMap<FileDescriptor, OwnedFd, N>,
}

impl LibcFileSystem {
    /// Creates a file system.
    pub fn new() -> Self {
        Self::default()
    }
}

impl<const N: usize> LibcFileSystem<N> {
    fn file(&mut self, descriptor: FileDescriptor) -> Result<BorrowedFd<'_>, FileError> {
        Ok(self
            .files
            .get(&descriptor)
            .ok_or(FileError::InvalidFileDescriptor)?
            .as_fd())
    }
}

impl<const N: usize> FileSystem for LibcFileSystem<N> {
    type Path = CStr;
    type PathBuf = CString<PATH_SIZE>;
    type Error = FileError;

    fn open(&mut self, path: &Self::Path, output: bool) -> Result<FileDescriptor, Self::Error> {
        let file = fs::open(
            path,
            if output {
                // spell-checker: disable-next-line
                OFlags::WRONLY | OFlags::CREATE | OFlags::TRUNC
            } else {
                // spell-checker: disable-next-line
                OFlags::RDONLY
            },
            // spell-checker: disable-next-line
            Mode::RUSR | Mode::WUSR | Mode::RGRP | Mode::WGRP | Mode::ROTH | Mode::WOTH,
        )
        .map_err(|_| FileError::Open)?;

        let descriptor = self.descriptor;

        self.files
            .insert(descriptor, file)
            .map_err(|_| FileError::InvalidFileDescriptor)?;
        self.descriptor = self.descriptor.wrapping_add(1);

        Ok(descriptor)
    }

    fn close(&mut self, descriptor: FileDescriptor) -> Result<(), Self::Error> {
        self.files.swap_remove(&descriptor);

        Ok(())
    }

    fn read(&mut self, descriptor: FileDescriptor) -> Result<Option<u8>, Self::Error> {
        let mut buffer = [0u8; 1];
        let count = io::read(self.file(descriptor)?, &mut buffer).map_err(|_| FileError::Read)?;

        Ok((count > 0).then_some(buffer[0]))
    }

    fn write(&mut self, descriptor: FileDescriptor, byte: u8) -> Result<(), Self::Error> {
        let buffer = [byte];

        io::write(self.file(descriptor)?, &buffer).map_err(|_| FileError::Write)?;

        Ok(())
    }

    fn flush(&mut self, descriptor: FileDescriptor) -> Result<(), Self::Error> {
        fs::fsync(self.file(descriptor)?).map_err(|_| FileError::Flush)?;

        Ok(())
    }

    fn delete(&mut self, path: &Self::Path) -> Result<(), Self::Error> {
        fs::unlink(path).map_err(|_| FileError::Delete)
    }

    fn exists(&self, path: &Self::Path) -> Result<bool, Self::Error> {
        Ok(fs::access(path, Access::EXISTS).is_ok())
    }

    fn decode_path<H: Heap>(memory: &Memory<H>, list: Value) -> Result<Self::PathBuf, Self::Error> {
        let mut path = decode_path::<PATH_SIZE, _>(memory, list).ok_or(FileError::PathDecode)?;

        path.push(0).map_err(|_| FileError::PathDecode)?;

        CString::from_bytes_with_nul(&path).map_err(|_| FileError::PathDecode)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::ffi::CString;
    use std::{fs, path::Path};

    const HEAP_SIZE: usize = 1 << 11;

    fn decode_c_str(path: &Path) -> CString {
        CString::new(path.as_os_str().as_encoded_bytes()).unwrap()
    }

    #[test]
    fn open() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");
        let other_path = directory.path().join("bar");
        fs::write(&other_path, []).unwrap();

        let mut file_system = LibcFileSystem::new();

        let descriptor = file_system.open(&decode_c_str(&path), true).unwrap();
        file_system.close(descriptor).unwrap();

        assert_eq!(
            fs::metadata(&path).unwrap().permissions(),
            fs::metadata(&other_path).unwrap().permissions()
        );
    }

    #[test]
    fn open_too_many_files() {
        const CAPACITY: usize = 4;

        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");
        fs::write(&path, []).unwrap();
        let path = decode_c_str(&path);

        let mut file_system = LibcFileSystem::<CAPACITY>::default();

        let descriptor = file_system.open(&path, false).unwrap();

        for _ in 1..CAPACITY {
            file_system.open(&path, false).unwrap();
        }

        assert_eq!(
            file_system.open(&path, false),
            Err(FileError::InvalidFileDescriptor)
        );

        file_system.close(descriptor).unwrap();

        assert!(file_system.open(&path, false).is_ok());
    }

    #[test]
    fn close() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");
        fs::write(&path, []).unwrap();

        let mut file_system = LibcFileSystem::new();

        let descriptor = file_system.open(&decode_c_str(&path), false).unwrap();
        file_system.close(descriptor).unwrap();
    }

    #[test]
    fn read() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");

        let mut file_system = LibcFileSystem::new();

        fs::write(&path, [42]).unwrap();

        let descriptor = file_system.open(&decode_c_str(&path), false).unwrap();

        assert_eq!(file_system.read(descriptor).unwrap(), Some(42));
        assert_eq!(file_system.read(descriptor).unwrap(), None);
    }

    #[test]
    fn write() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");

        let mut file_system = LibcFileSystem::new();

        let descriptor = file_system.open(&decode_c_str(&path), true).unwrap();

        file_system.write(descriptor, 42).unwrap();
        file_system.close(descriptor).unwrap();

        let descriptor = file_system.open(&decode_c_str(&path), false).unwrap();
        assert_eq!(file_system.read(descriptor).unwrap(), Some(42));
        assert_eq!(file_system.read(descriptor).unwrap(), None);
        file_system.close(descriptor).unwrap();
    }

    #[test]
    fn flush() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");

        let mut file_system = LibcFileSystem::new();

        let descriptor = file_system.open(&decode_c_str(&path), true).unwrap();

        file_system.flush(descriptor).unwrap();
        file_system.close(descriptor).unwrap();
    }

    #[test]
    fn delete() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");
        fs::write(&path, []).unwrap();

        let mut file_system = LibcFileSystem::new();

        file_system.delete(&decode_c_str(&path)).unwrap();

        assert!(!path.exists());
    }

    #[test]
    fn exists() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("foo");
        fs::write(&path, []).unwrap();

        let file_system = LibcFileSystem::new();

        assert!(file_system.exists(&decode_c_str(&path)).unwrap());
        assert!(
            !file_system
                .exists(&decode_c_str(&directory.path().join("bar")))
                .unwrap()
        );
        assert!(
            !file_system
                .exists(&decode_c_str(&path.join("bar")))
                .unwrap()
        );
        assert!(
            !file_system
                .exists(&decode_c_str(&directory.path().join("a".repeat(256))))
                .unwrap()
        );
    }

    #[test]
    fn decode_path() {
        let mut memory = Memory::new([Default::default(); HEAP_SIZE]).unwrap();
        let list = memory.build_raw_string("foo").unwrap();

        assert_eq!(
            <LibcFileSystem>::decode_path(&memory, list.into())
                .unwrap()
                .to_str(),
            Ok("foo")
        );
    }

    #[test]
    fn decode_longest_path() {
        let mut memory = Memory::new([Default::default(); HEAP_SIZE]).unwrap();
        let path = "a".repeat(PATH_SIZE - 1);
        let list = memory.build_raw_string(&path).unwrap();

        assert_eq!(
            <LibcFileSystem>::decode_path(&memory, list.into())
                .unwrap()
                .to_str(),
            Ok(path.as_str())
        );
    }

    #[test]
    fn decode_too_long_path() {
        let mut memory = Memory::new([Default::default(); HEAP_SIZE]).unwrap();
        let list = memory.build_raw_string(&"a".repeat(PATH_SIZE)).unwrap();

        assert_eq!(
            <LibcFileSystem>::decode_path(&memory, list.into()),
            Err(FileError::PathDecode)
        );
    }
}
