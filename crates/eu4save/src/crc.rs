//! The CRC-32 of zip entries on wasm, which has no instructions to speed it up.
//!
//! A CRC takes the bits of the data as the coefficients of one polynomial, where
//! adding is xor, and is the remainder of dividing that by a fixed polynomial.
//! So adding a multiple of the fixed polynomial to the data does not change the
//! CRC. This multiple has only four terms, all a whole number of bytes apart:
//!
//! ```text
//! x^(8 * 3006) + x^(8 * 2866) + x^(8 * 2215) + 1
//! ```
//!
//! Multiplied by a byte and added, its first term cancels that byte, and the
//! others land 140, 791, and 3006 bytes later. So a byte can be removed from the
//! data by xoring it into those three bytes, which leaves 3006 bytes to compute
//! a CRC of. A CRC is computed with table lookups that wait on earlier ones,
//! while these xors need no lookups and can be done on many bytes at once. This
//! is known as Chorba: <https://arxiv.org/abs/2412.16398>
//!
//! Saves are mostly read tens of KiB at a time, so these distances favor long
//! reads. To be replaced by `rawzip::Crc32` once a release of rawzip folds too.

const NEAR: usize = 140;
const MIDDLE: usize = 791;
const FAR: usize = 3006;

/// How many bytes are folded before the folded bytes are moved to the front.
const CHUNK: usize = 8 * 1024;

/// How many bytes are folded at once, which is at most `NEAR`.
const BLOCK: usize = 128;

/// Computes the same CRC as [`rawzip::Crc32`].
pub(crate) struct Crc32 {
    /// The last `FAR` bytes, with the bytes before them folded in, followed
    /// by room for a chunk.
    buf: Box<[u8; FAR + CHUNK]>,
}

impl Crc32 {
    pub(crate) fn new() -> Self {
        // A CRC starts with all bits set, the same as if the first 4 bytes were
        // inverted. These bytes are `FAR` before those, so they are folded into
        // them.
        let mut buf = Box::new([0; FAR + CHUNK]);
        buf[..4].fill(0xff);
        Crc32 { buf }
    }

    pub(crate) fn update(&mut self, data: &[u8]) {
        for chunk in data.chunks(CHUNK) {
            self.fold(chunk);
        }
    }

    /// Append at most `CHUNK` bytes.
    fn fold(&mut self, chunk: &[u8]) {
        let (blocks, rest) = chunk.as_chunks::<BLOCK>();
        let mut at = FAR;
        for block in blocks {
            let (before, after) = self.buf.split_at_mut(at);
            let (Some(before), Some(out)) =
                (before.last_chunk::<FAR>(), after.first_chunk_mut::<BLOCK>())
            else {
                unreachable!("a chunk is larger than the buffer");
            };

            // Wasm has 64 bit integers without SIMD
            for i in (0..BLOCK).step_by(8) {
                let word = word(block, i)
                    ^ word(before, FAR - NEAR + i)
                    ^ word(before, FAR - MIDDLE + i)
                    ^ word(before, i);
                out[i..i + 8].copy_from_slice(&word.to_le_bytes());
            }
            at += BLOCK;
        }

        for &b in rest {
            self.buf[at] = b ^ self.buf[at - NEAR] ^ self.buf[at - MIDDLE] ^ self.buf[at - FAR];
            at += 1;
        }

        self.buf.copy_within(chunk.len()..chunk.len() + FAR, 0);
    }

    pub(crate) fn checksum(&self) -> u32 {
        let Some(mut tail) = self.buf.first_chunk::<FAR>().copied() else {
            unreachable!("the buffer holds the last bytes");
        };

        // The last bytes are not removed from the data, so take what was
        // folded out of them back out.
        for i in (NEAR..FAR).rev() {
            tail[i] ^= tail[i - NEAR];
            if i >= MIDDLE {
                tail[i] ^= tail[i - MIDDLE];
            }
        }

        // `crc32` inverts the first 4 bytes too, but `new` already did that
        // for the data, so cancel it out.
        for b in &mut tail[..4] {
            *b = !*b;
        }
        rawzip::crc32(&tail)
    }
}

#[inline(always)]
fn word<const N: usize>(data: &[u8; N], at: usize) -> u64 {
    let mut word = [0; 8];
    word.copy_from_slice(&data[at..at + 8]);
    u64::from_le_bytes(word)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn matches_the_crc_of_rawzip() {
        // xorshift
        let mut state = 1u64;
        let data: Vec<u8> = std::iter::repeat_with(|| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state as u8
        })
        .take(70_000)
        .collect();

        let lens = (0..300)
            .chain((300..7000).step_by(37))
            .chain([3005, 3006, 3007, 3010])
            .chain([8191, 8192, 8195, 8196, 8197, 16_389, 70_000]);
        for len in lens {
            let data = &data[..len];
            let expected = rawzip::crc32(data);
            for step in [1, 3, 7, 4096, 32_768, 70_000] {
                let mut crc = Crc32::new();
                for part in data.chunks(step) {
                    crc.update(part);
                }
                assert_eq!(crc.checksum(), expected, "{len} bytes by {step}");
            }
        }
    }
}
