//! Devices based on libc.

mod buffer;
mod buffer_mut;
mod buffered_reader;
mod device;
mod error;
mod line_writer;
mod read;
mod sink;
mod source;
mod stderr;
mod stdin;
mod stdio;
mod stdout;
mod write;

pub use buffer::Buffer;
pub use buffer_mut::BufferMut;
pub use device::ReadWriteDevice;
pub use error::LibcError;
pub use read::Read;
pub use stderr::Stderr;
pub use stdin::Stdin;
pub use stdout::Stdout;
pub use write::Write;
