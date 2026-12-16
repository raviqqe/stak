mod bit_reader;
mod decompress;

use self::decompress::HuffmanDecompressIterator;

/// Huffman compression for LZSS-compressed bytes.
pub trait Huffman {
    /// Decompresses bytes.
    fn decompress(self) -> impl Iterator<Item = u8>;
}

impl<I: IntoIterator<Item = u8>> Huffman for I {
    fn decompress(self) -> impl Iterator<Item = u8> {
        HuffmanDecompressIterator::new(self.into_iter())
    }
}
