//! Bytecode compression.

#![no_std]

#[cfg(test)]
extern crate alloc;
#[cfg(test)]
extern crate std;

mod bit_reader;
mod compress;
mod decompress;
mod huffman;
mod ring_buffer;

use self::{
    compress::LzssCompressionIterator, decompress::LzssDecompressionIterator,
    huffman::HuffmanDecompressionIterator,
};

/// The maximum window size.
pub const MAX_WINDOW_SIZE: usize = 1 << 8;

/// The maximum match length.
pub const MAX_LENGTH: usize = 1 << 7;

/// LZSS compression for 7-bit bytes.
pub trait Lzss {
    /// Compresses bytes.
    fn compress<const W: usize>(self) -> impl Iterator<Item = u8>;

    /// Decompresses bytes.
    fn decompress<const W: usize>(self) -> impl Iterator<Item = u8>;
}

impl<I: IntoIterator<Item = u8>> Lzss for I {
    fn compress<const B: usize>(self) -> impl Iterator<Item = u8> {
        LzssCompressionIterator::<B, _>::new(self.into_iter())
    }

    fn decompress<const W: usize>(self) -> impl Iterator<Item = u8> {
        LzssDecompressionIterator::<W, _>::new(self.into_iter())
    }
}

/// Huffman compression for LZSS-compressed bytes.
pub trait Huffman {
    /// Decompresses bytes.
    fn decompress(self) -> impl Iterator<Item = u8>;
}

impl<I: IntoIterator<Item = u8>> Huffman for I {
    fn decompress(self) -> impl Iterator<Item = u8> {
        HuffmanDecompressionIterator::new(self.into_iter())
    }
}

#[cfg(test)]
mod tests {
    use super::{Lzss, MAX_LENGTH, MAX_WINDOW_SIZE};
    use alloc::vec::Vec;
    use core::iter::repeat_n;
    use pretty_assertions::assert_eq;
    use quickcheck_macros::quickcheck;

    const WINDOW_SIZE: usize = 8;
    const BUFFER_SIZE: usize = WINDOW_SIZE + MAX_LENGTH;

    #[test]
    fn empty() {
        let data = [];

        assert_eq!(
            data.iter()
                .copied()
                .compress::<BUFFER_SIZE>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<u8>>(),
            data
        );
    }

    #[test]
    fn byte() {
        let data = [42];

        assert_eq!(
            data.iter()
                .copied()
                .compress::<BUFFER_SIZE>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<u8>>(),
            data
        );
    }

    #[test]
    fn two_bytes() {
        let data = [1, 2];

        assert_eq!(
            data.iter()
                .copied()
                .compress::<BUFFER_SIZE>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<u8>>(),
            data
        );
    }

    #[test]
    fn three_bytes() {
        let data = [1, 2, 3];

        assert_eq!(
            data.iter()
                .copied()
                .compress::<BUFFER_SIZE>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<u8>>(),
            data
        );
    }

    #[test]
    fn ascii_string() {
        let data = b"ABABABABABABABABABABA123123123123";

        assert_eq!(
            data.iter()
                .copied()
                .compress::<BUFFER_SIZE>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<u8>>(),
            data
        );
    }

    #[test]
    fn uninitialized_zeros() {
        let data = [0, 0, 0, 0, 0, 0];

        assert_eq!(
            data.iter()
                .copied()
                .compress::<BUFFER_SIZE>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<u8>>(),
            data
        );
    }

    #[test]
    fn max_length() {
        const WINDOW_SIZE: usize = 1;
        let data = repeat_n(42, MAX_LENGTH + 1).collect::<Vec<_>>();

        assert_eq!(
            data.iter()
                .copied()
                .compress::<{ WINDOW_SIZE + MAX_LENGTH }>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<_>>(),
            data
        );
    }

    #[test]
    fn max_offset() {
        const WINDOW_SIZE: usize = 128;
        let data = repeat_n(0..128, 2).flatten().collect::<Vec<_>>();

        assert_eq!(
            data.iter()
                .copied()
                .compress::<{ WINDOW_SIZE + MAX_LENGTH }>()
                .decompress::<WINDOW_SIZE>()
                .collect::<Vec<_>>(),
            data
        );
    }

    #[quickcheck]
    fn random(data: Vec<u8>) -> bool {
        let data = data.into_iter().map(|x| x >> 1).collect::<Vec<_>>();

        data.iter()
            .copied()
            .compress::<{ WINDOW_SIZE + MAX_LENGTH }>()
            .decompress::<WINDOW_SIZE>()
            .collect::<Vec<_>>()
            == data
    }

    #[quickcheck]
    fn random_max(data: Vec<u8>) -> bool {
        let data = data.into_iter().map(|x| x >> 1).collect::<Vec<_>>();

        data.iter()
            .copied()
            .compress::<{ MAX_WINDOW_SIZE + MAX_LENGTH }>()
            .decompress::<MAX_WINDOW_SIZE>()
            .collect::<Vec<_>>()
            == data
    }
}
