#[derive(Debug)]
pub struct BitReader<I: Iterator<Item = u8>> {
    iterator: I,
    buffer: usize,
    length: usize,
}

impl<I: Iterator<Item = u8>> BitReader<I> {
    pub const fn new(iterator: I) -> Self {
        Self {
            iterator,
            buffer: 0,
            length: 0,
        }
    }

    /// Reads bits from the most significant one of each byte.
    ///
    /// The count must be at most 8.
    pub fn read(&mut self, count: usize) -> Option<usize> {
        if self.length < count {
            self.buffer = self.buffer << 8 | self.iterator.next()? as usize;
            self.length += 8;
        }

        self.length -= count;
        let bits = self.buffer >> self.length;
        self.buffer &= (1 << self.length) - 1;

        Some(bits)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use pretty_assertions::assert_eq;

    #[test]
    fn read_nothing() {
        assert_eq!(BitReader::new([].into_iter()).read(0), Some(0));
        assert_eq!(BitReader::new([].into_iter()).read(1), None);
    }

    #[test]
    fn read_bit() {
        let mut reader = BitReader::new([0b1010_0000].into_iter());

        assert_eq!(reader.read(1), Some(1));
        assert_eq!(reader.read(1), Some(0));
        assert_eq!(reader.read(1), Some(1));
        assert_eq!(reader.read(1), Some(0));
    }

    #[test]
    fn read_bits() {
        let mut reader = BitReader::new([0b1011_0011, 0b1100_0000].into_iter());

        assert_eq!(reader.read(3), Some(0b101));
        assert_eq!(reader.read(7), Some(0b100_1111));
        assert_eq!(reader.read(6), Some(0));
        assert_eq!(reader.read(1), None);
    }

    #[test]
    fn read_byte_across_bytes() {
        let mut reader = BitReader::new([0b1010_1100, 0b0011_0101].into_iter());

        assert_eq!(reader.read(4), Some(0b1010));
        assert_eq!(reader.read(8), Some(0b1100_0011));
        assert_eq!(reader.read(4), Some(0b0101));
        assert_eq!(reader.read(1), None);
    }
}
