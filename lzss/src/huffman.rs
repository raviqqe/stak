use crate::bit_reader::BitReader;
use core::mem::replace;

// A match token of a length that the compressor never emits.
const END_TOKEN: u8 = 1;
const MAX_CODE_LENGTH: usize = 15;
const CODE_LENGTH_BITS: usize = 4;
const SYMBOL_COUNT: usize = 1 << 8;

/// Huffman decoding iterator.
pub struct HuffmanDecodingIterator<I: Iterator<Item = u8>> {
    reader: BitReader<I>,
    tables: [Table; 2],
    offset: bool,
}

impl<I: Iterator<Item = u8>> HuffmanDecodingIterator<I> {
    pub fn new(iterator: I) -> Self {
        let mut reader = BitReader::new(iterator);
        let mut tables = [Table::new(), Table::new()];

        for table in &mut tables {
            if table.read(&mut reader).is_none() {
                break;
            }
        }

        Self {
            reader,
            tables,
            offset: false,
        }
    }
}

impl<I: Iterator<Item = u8>> Iterator for HuffmanDecodingIterator<I> {
    type Item = u8;

    // Keep the code size small.
    #[inline(never)]
    fn next(&mut self) -> Option<Self::Item> {
        let offset = replace(&mut self.offset, false);
        let symbol = self.tables[offset as usize].decode(&mut self.reader)?;

        if !offset {
            if symbol == END_TOKEN {
                return None;
            }

            self.offset = !symbol.is_multiple_of(2);
        }

        Some(symbol)
    }
}

/// A canonical Huffman code table.
struct Table {
    counts: [u16; MAX_CODE_LENGTH],
    symbols: [u8; SYMBOL_COUNT],
}

impl Table {
    const fn new() -> Self {
        Self {
            counts: [0; MAX_CODE_LENGTH],
            symbols: [0; SYMBOL_COUNT],
        }
    }

    // Keep the code size small.
    #[inline(never)]
    fn read(&mut self, reader: &mut BitReader<impl Iterator<Item = u8>>) -> Option<()> {
        let mut lengths = [0; 2];
        let mut space = 0;

        for symbol in 0..=u8::MAX {
            let length = &mut lengths[symbol as usize % 2];

            if reader.read(1)? != 0 {
                *length = reader.read(CODE_LENGTH_BITS)?;
            }

            if *length > 0 {
                self.counts[*length - 1] += 1;
                let index = self.counts[..*length].iter().sum::<u16>() as usize - 1;
                self.symbols.copy_within(index..SYMBOL_COUNT - 1, index + 1);
                self.symbols[index] = symbol;
                space += 1 << (MAX_CODE_LENGTH - *length);
            }
        }

        // Reject over-subscribed codes.
        if space > 1 << MAX_CODE_LENGTH {
            self.counts = [0; MAX_CODE_LENGTH];
            return None;
        }

        Some(())
    }

    fn decode(&self, reader: &mut BitReader<impl Iterator<Item = u8>>) -> Option<u8> {
        // A code relative to the first code of its length.
        let mut code = 0;
        let mut index = 0;

        for &count in &self.counts {
            let count = count as usize;
            code |= reader.read(1)?;

            if code < count {
                return self.symbols.get(index + code).copied();
            }

            index += count;
            code = (code - count) << 1;
        }

        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Lzss, MAX_LENGTH, MAX_WINDOW_SIZE};
    use alloc::vec::Vec;
    use pretty_assertions::assert_eq;
    use quickcheck_macros::quickcheck;

    type Lengths = [usize; SYMBOL_COUNT];

    fn split_symbols(tokens: &[u8]) -> Vec<(usize, u8)> {
        let mut offset = false;

        tokens
            .iter()
            .chain([&END_TOKEN])
            .map(|&symbol| {
                let table = offset as usize;
                offset = !offset && !symbol.is_multiple_of(2);
                (table, symbol)
            })
            .collect()
    }

    fn build_lengths(counts: [usize; SYMBOL_COUNT]) -> Lengths {
        let mut nodes = counts
            .iter()
            .enumerate()
            .filter(|(_, count)| **count > 0)
            .map(|(symbol, count)| (*count, Vec::from([symbol])))
            .collect::<Vec<_>>();
        let mut lengths = [0; SYMBOL_COUNT];

        if let [(_, symbols)] = nodes.as_slice() {
            lengths[symbols[0]] = 1;
        }

        while nodes.len() > 1 {
            nodes.sort_by_key(|(count, _)| usize::MAX - count);
            let (count, mut symbols) = nodes.pop().unwrap();
            let (other_count, other_symbols) = nodes.pop().unwrap();
            symbols.extend(other_symbols);

            for &symbol in &symbols {
                lengths[symbol] += 1;
            }

            nodes.push((count + other_count, symbols));
        }

        if lengths.iter().any(|&length| length > MAX_CODE_LENGTH) {
            build_lengths(counts.map(|count| count.div_ceil(2)))
        } else {
            lengths
        }
    }

    fn write_bits(bits: &mut Vec<bool>, value: usize, length: usize) {
        for index in (0..length).rev() {
            bits.push(value >> index & 1 == 1);
        }
    }

    fn write_header(bits: &mut Vec<bool>, lengths: &[Lengths; 2]) {
        for lengths in lengths {
            for (symbol, &length) in lengths.iter().enumerate() {
                if length == symbol.checked_sub(2).map_or(0, |symbol| lengths[symbol]) {
                    write_bits(bits, 0, 1);
                } else {
                    write_bits(bits, 1, 1);
                    write_bits(bits, length, CODE_LENGTH_BITS);
                }
            }
        }
    }

    fn build_codes(lengths: &Lengths) -> [usize; SYMBOL_COUNT] {
        let mut codes = [0; SYMBOL_COUNT];
        let mut code = 0;

        for length in 1..=MAX_CODE_LENGTH {
            for (symbol, _) in lengths
                .iter()
                .enumerate()
                .filter(|(_, other)| **other == length)
            {
                codes[symbol] = code;
                code += 1;
            }

            code <<= 1;
        }

        codes
    }

    fn pack_bits(bits: &[bool]) -> Vec<u8> {
        bits.chunks(8)
            .map(|bits| {
                bits.iter()
                    .enumerate()
                    .map(|(index, &bit)| u8::from(bit) << (7 - index))
                    .sum()
            })
            .collect()
    }

    fn encode_with_lengths(lengths: [Lengths; 2], tokens: &[u8]) -> Vec<u8> {
        let mut bits = Vec::new();

        write_header(&mut bits, &lengths);

        let codes = lengths.each_ref().map(build_codes);

        for (table, symbol) in split_symbols(tokens) {
            let symbol = symbol as usize;
            write_bits(&mut bits, codes[table][symbol], lengths[table][symbol]);
        }

        pack_bits(&bits)
    }

    fn encode(tokens: &[u8]) -> Vec<u8> {
        let mut counts = [[0; SYMBOL_COUNT]; 2];

        for (table, symbol) in split_symbols(tokens) {
            counts[table][symbol as usize] += 1;
        }

        encode_with_lengths(counts.map(build_lengths), tokens)
    }

    fn decode(bytes: &[u8]) -> Vec<u8> {
        HuffmanDecodingIterator::new(bytes.iter().copied()).collect()
    }

    #[test]
    fn decode_nothing() {
        assert_eq!(decode(&[]), []);
    }

    #[test]
    fn decode_end() {
        assert_eq!(decode(&encode(&[])), []);
    }

    #[test]
    fn decode_literal() {
        assert_eq!(decode(&encode(&[42])), [42]);
    }

    #[test]
    fn decode_literals() {
        let tokens = [2, 4, 6, 4, 2, 2, 254, 0];

        assert_eq!(decode(&encode(&tokens)), tokens);
    }

    #[test]
    fn decode_match() {
        let tokens = [2, 5, 0];

        assert_eq!(decode(&encode(&tokens)), tokens);
    }

    #[test]
    fn decode_matches() {
        let tokens = [2, 4, 5, 1, 255, 0, 8, 7, 255];

        assert_eq!(decode(&encode(&tokens)), tokens);
    }

    #[test]
    fn decode_all_symbols() {
        let tokens = (0..=u8::MAX)
            .step_by(2)
            .chain((0..=u8::MAX).flat_map(|offset| [(offset | 1).max(3), offset]))
            .collect::<Vec<_>>();

        assert_eq!(decode(&encode(&tokens)), tokens);
    }

    #[test]
    fn decode_max_code_length() {
        let mut lengths = [[0; SYMBOL_COUNT]; 2];

        for (length, symbol) in (1..=MAX_CODE_LENGTH).zip((0..).step_by(2)) {
            lengths[0][symbol] = length;
        }

        lengths[0][END_TOKEN as usize] = MAX_CODE_LENGTH;
        let tokens = [28, 26, 0, 28, 2];

        assert_eq!(decode(&encode_with_lengths(lengths, &tokens)), tokens);
    }

    #[test]
    fn decode_flattened_code() {
        let mut tokens = Vec::new();
        let mut counts = (1, 1);

        for symbol in (0..64).step_by(2) {
            tokens.extend((0..counts.0).map(|_| symbol));
            counts = (counts.1, counts.0 + counts.1);
        }

        assert_eq!(decode(&encode(&tokens)), tokens);
    }

    #[test]
    fn decode_invalid_code() {
        let mut lengths = [[0; SYMBOL_COUNT]; 2];
        lengths[0][0] = 1;
        let mut bits = Vec::new();

        write_header(&mut bits, &lengths);
        write_bits(&mut bits, 0b001, 3);

        assert_eq!(decode(&pack_bits(&bits)), [0, 0]);
    }

    #[test]
    fn decode_over_subscribed_code() {
        let mut lengths = [[0; SYMBOL_COUNT]; 2];

        for symbol in [0, 1, 2, 4] {
            lengths[0][symbol] = 1;
        }

        assert_eq!(decode(&encode_with_lengths(lengths, &[0])), []);
    }

    #[test]
    fn decode_truncated_header() {
        let bytes = encode(&[2, 5, 0]);

        for length in 0..SYMBOL_COUNT / 4 {
            assert_eq!(decode(&bytes[..length]), []);
        }
    }

    #[test]
    fn decode_truncated_bytes() {
        let tokens = [2, 4, 5, 1, 255, 0, 8, 7, 255];
        let bytes = encode(&tokens);

        for length in 0..bytes.len() {
            let decoded = decode(&bytes[..length]);

            assert!(tokens.starts_with(&decoded));
        }
    }

    #[quickcheck]
    fn decode_random_bytes(bytes: Vec<u8>) -> bool {
        HuffmanDecodingIterator::new(bytes.iter().copied()).count() <= 8 * bytes.len()
    }

    #[quickcheck]
    fn decode_corrupted_bytes(data: Vec<u8>, index: usize, bit: u8) -> bool {
        let mut bytes = encode(
            &data
                .iter()
                .map(|x| x >> 1)
                .compress::<{ MAX_WINDOW_SIZE + MAX_LENGTH }>()
                .collect::<Vec<_>>(),
        );
        let length = bytes.len();
        bytes[index % length] ^= 1 << (bit % 8);

        HuffmanDecodingIterator::new(bytes.iter().copied()).count() <= 8 * length
    }

    #[quickcheck]
    fn round_trip(data: Vec<u8>) -> bool {
        let data = data.into_iter().map(|x| x >> 1).collect::<Vec<_>>();
        let tokens = data
            .iter()
            .copied()
            .compress::<{ MAX_WINDOW_SIZE + MAX_LENGTH }>()
            .collect::<Vec<_>>();

        decode(&encode(&tokens)) == tokens
            && decode(&encode(&tokens))
                .into_iter()
                .decompress::<MAX_WINDOW_SIZE>()
                .collect::<Vec<_>>()
                == data
    }
}
