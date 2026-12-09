#[derive(Debug)]
pub struct BitReader<I: Iterator<Item = u8>> {
    iterator: I,
    byte: u8,
    length: u8,
}

impl<I: Iterator<Item = u8>> BitReader<I> {
    pub const fn new(iterator: I) -> Self {
        Self {
            iterator,
            byte: 0,
            length: 0,
        }
    }

    /// Reads bits from the most significant one of each byte.
    pub fn read(&mut self, count: usize) -> Option<usize> {
        let mut bits = 0;

        for _ in 0..count {
            if self.length == 0 {
                self.byte = self.iterator.next()?;
                self.length = 8;
            }

            self.length -= 1;
            bits = bits << 1 | (self.byte >> self.length & 1) as usize;
        }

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
}
