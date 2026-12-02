//! `U64` as a tree (lib/wasm/u64.disp): a balanced depth-6 tree of `fork(lo, hi)` over 64
//! bits, bit 1 = `true` = leaf, bit 0 = `false` = stem(leaf). Bit `i` sits on the path read
//! from bit 5 of `i` down to bit 0 (0 = left, 1 = right), so the low half is always on the left.
//!
//! The all-zero subtree of each height is built once per session and rooted, so encoding 0 or
//! a small number reuses it and decoding stops at it without descending; the all-one subtrees
//! likewise, built the first time a run of ones is encoded.

use crate::arena::{Arena, Node};

/// Low `bits` bits set (`bits` ≤ 64).
#[inline]
fn mask(bits: u32) -> u64 {
    if bits >= 64 {
        u64::MAX
    } else {
        (1u64 << bits) - 1
    }
}

impl Arena {
    /// Build the all-zero subtrees of every height (idempotent; 6 nodes the first time).
    #[inline]
    pub(crate) fn ensure_u64_consts(&mut self) {
        if self.wasm.zeros[6] != 0 {
            return;
        }
        let mut z = self.ff;
        self.wasm.zeros[0] = z;
        for k in 1..7 {
            z = self.fork(z, z);
            self.wasm.zeros[k] = z;
        }
    }

    /// The all-one subtree of height `level`, built on first use.
    fn ones(&mut self, level: u32) -> u32 {
        let l = level as usize;
        if self.wasm.ones[l] == 0 {
            self.wasm.ones[l] = if l == 0 {
                self.tt
            } else {
                let o = self.ones(level - 1);
                self.fork(o, o)
            };
        }
        self.wasm.ones[l]
    }

    /// The tree of `v`.
    pub(crate) fn encode_u64(&mut self, v: u64) -> u32 {
        self.ensure_u64_consts();
        self.encode_bits(v, 6)
    }

    /// `v`'s low `2^level` bits as a subtree of height `level`.
    fn encode_bits(&mut self, v: u64, level: u32) -> u32 {
        let width = 1u32 << level;
        if v == 0 {
            return self.wasm.zeros[level as usize];
        }
        if v == mask(width) {
            return self.ones(level);
        }
        let half = width / 2;
        let lo = self.encode_bits(v & mask(half), level - 1);
        let hi = self.encode_bits(v >> half, level - 1);
        self.fork(lo, hi)
    }

    /// The word a tree encodes; `None` for any other tree.
    pub(crate) fn decode_u64(&mut self, h: u32) -> Option<u64> {
        self.ensure_u64_consts();
        if h == self.wasm.zeros[6] {
            return Some(0);
        }
        self.decode_bits(h, 6)
    }

    fn decode_bits(&self, h: u32, level: u32) -> Option<u64> {
        if h == self.wasm.zeros[level as usize] {
            return Some(0);
        }
        if level == 0 {
            return (h == self.tt).then_some(1); // else neither true nor false
        }
        if h == self.wasm.ones[level as usize] && h != 0 {
            return Some(mask(1 << level));
        }
        match self.node(h) {
            Node::Fork(lo, hi) => {
                let half = 1u32 << (level - 1);
                Some(self.decode_bits(lo, level - 1)? | self.decode_bits(hi, level - 1)? << half)
            }
            _ => None,
        }
    }
}
