//! An order of rows that a seed and the position of each row give: the score of a row,
//! 64 bits that look random, by which a sample chooses. A score depends on nothing else,
//! so it is the same on every machine, with any number of threads, and whichever other
//! rows are scored.
//!
//! The scores are the output of the stream cipher ChaCha with 8 rounds (Bernstein 2008),
//! with a counter and a nonce of 64 bits. The key is the SHA-256 of `R8 sample 1`, a zero
//! byte, `rows`, a zero byte, and the 8 bytes of the seed, the lowest first; the nonce is
//! 0. The score of the row `i`, from 0, is the word `i % 8` of the block `i / 8`, a block
//! being 8 words of 64 bits, the lowest byte first.

use crate::canonical::sha256;

/// The blocks computed side by side.
const LANES: usize = 8;

/// The scores of a block.
const WORDS: u64 = 8;

/// The rows whose scores one computation gives.
const ROWS: u64 = LANES as u64 * WORDS;

/// The scores of the rows of one seed.
pub(crate) struct RowScores {
    key: [u32; 8],
    /// The scores of the rows from `first`, where they are computed.
    held: [u64; ROWS as usize],
    first: Option<u64>,
}

impl RowScores {
    /// The scores that `seed` gives.
    pub fn new(seed: u64) -> RowScores {
        let digest = sha256(&[&b"R8 sample 1\0rows\0"[..], &seed.to_le_bytes()].concat());
        let (words, _) = digest.as_chunks::<4>();
        RowScores {
            key: std::array::from_fn(|i| u32::from_le_bytes(words[i])),
            held: [0; ROWS as usize],
            first: None,
        }
    }

    /// `row -> score`: the score of a row by its position from 0. Rows given in order cost
    /// least, since 64 neighbors are computed at once.
    #[inline]
    pub fn of(&mut self, row: u64) -> u64 {
        let first = row - row % ROWS;
        if self.first != Some(first) {
            self.compute(first);
        }
        self.held[(row - first) as usize]
    }

    #[cold]
    fn compute(&mut self, first: u64) {
        let blocks = chacha8(&self.key, first / WORDS);
        let (of_blocks, _) = self.held.as_chunks_mut::<{ WORDS as usize }>();
        for (lane, block) in of_blocks.iter_mut().enumerate() {
            for (w, score) in block.iter_mut().enumerate() {
                let half = |i: usize| u64::from(blocks[i][lane]);
                *score = half(2 * w) | half(2 * w + 1) << 32;
            }
        }
        self.first = Some(first);
    }
}

/// The 16 words of the blocks `counter` to `counter + LANES - 1` of ChaCha with 8 rounds
/// under `key`, with the nonce 0: the word `i` of the block `lane` at `[i][lane]`.
fn chacha8(key: &[u32; 8], counter: u64) -> [[u32; LANES]; 16] {
    let mut start = [[0; LANES]; 16];
    // "expand 32-byte k", as four words.
    let constants = [0x6170_7865, 0x3320_646e, 0x7962_2d32, 0x6b20_6574];
    for (word, value) in start.iter_mut().zip(constants.iter().chain(key)) {
        *word = [*value; LANES];
    }
    for lane in 0..LANES {
        let at = counter + lane as u64;
        start[12][lane] = at as u32;
        start[13][lane] = (at >> 32) as u32;
    }
    let mut x = start;
    for _ in 0..4 {
        quarter(&mut x, 0, 4, 8, 12);
        quarter(&mut x, 1, 5, 9, 13);
        quarter(&mut x, 2, 6, 10, 14);
        quarter(&mut x, 3, 7, 11, 15);
        quarter(&mut x, 0, 5, 10, 15);
        quarter(&mut x, 1, 6, 11, 12);
        quarter(&mut x, 2, 7, 8, 13);
        quarter(&mut x, 3, 4, 9, 14);
    }
    for (word, from) in x.iter_mut().zip(&start) {
        for (a, b) in word.iter_mut().zip(from) {
            *a = a.wrapping_add(*b);
        }
    }
    x
}

/// The quarter round of ChaCha over the words `a`, `b`, `c`, and `d` of each block.
#[inline(always)]
fn quarter(x: &mut [[u32; LANES]; 16], a: usize, b: usize, c: usize, d: usize) {
    for (to, from, turned, bits) in [(a, b, d, 16), (c, d, b, 12), (a, b, d, 8), (c, d, b, 7)] {
        for lane in 0..LANES {
            x[to][lane] = x[to][lane].wrapping_add(x[from][lane]);
            x[turned][lane] = (x[turned][lane] ^ x[to][lane]).rotate_left(bits);
        }
    }
}

#[cfg(test)]
mod tests;
