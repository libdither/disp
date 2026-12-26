//! Pure zero-dependency FIPS 180-4 SHA-256 + canonical Disp Merkle tree hasher
//! matching `lib/crypto/sha256.disp` and `core/kernel.lock.json` bit-for-bit.

use crate::arena::{Arena, Node};
use rustc_hash::FxHashMap;

const K: [u32; 64] = [
    0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
];

#[inline]
fn compress_block(h: &mut [u32; 8], chunk: &[u8; 64]) {
    let mut w = [0u32; 64];
    for i in 0..16 {
        w[i] = u32::from_be_bytes([chunk[4 * i], chunk[4 * i + 1], chunk[4 * i + 2], chunk[4 * i + 3]]);
    }
    for i in 16..64 {
        let s0 = w[i - 15].rotate_right(7) ^ w[i - 15].rotate_right(18) ^ (w[i - 15] >> 3);
        let s1 = w[i - 2].rotate_right(17) ^ w[i - 2].rotate_right(19) ^ (w[i - 2] >> 10);
        w[i] = w[i - 16].wrapping_add(s0).wrapping_add(w[i - 7]).wrapping_add(s1);
    }
    let [mut a, mut b, mut c, mut d, mut e, mut f, mut g, mut hh] = *h;
    for i in 0..64 {
        let s1 = e.rotate_right(6) ^ e.rotate_right(11) ^ e.rotate_right(25);
        let ch = (e & f) ^ ((!e) & g);
        let t1 = hh.wrapping_add(s1).wrapping_add(ch).wrapping_add(K[i]).wrapping_add(w[i]);
        let s0 = a.rotate_right(2) ^ a.rotate_right(13) ^ a.rotate_right(22);
        let maj = (a & b) ^ (a & c) ^ (b & c);
        let t2 = s0.wrapping_add(maj);
        hh = g;
        g = f;
        f = e;
        e = d.wrapping_add(t1);
        d = c;
        c = b;
        b = a;
        a = t1.wrapping_add(t2);
    }
    h[0] = h[0].wrapping_add(a);
    h[1] = h[1].wrapping_add(b);
    h[2] = h[2].wrapping_add(c);
    h[3] = h[3].wrapping_add(d);
    h[4] = h[4].wrapping_add(e);
    h[5] = h[5].wrapping_add(f);
    h[6] = h[6].wrapping_add(g);
    h[7] = h[7].wrapping_add(hh);
}

pub fn sha256_bytes(msg: &[u8]) -> [u8; 32] {
    let mut h: [u32; 8] = [
        0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
        0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19,
    ];
    let bit_len = (msg.len() as u64).wrapping_mul(8);
    let mut chunks = msg.chunks_exact(64);
    for chunk in &mut chunks {
        compress_block(&mut h, chunk.try_into().unwrap());
    }
    let rem = chunks.remainder();
    let mut tail = [0u8; 128];
    tail[..rem.len()].copy_from_slice(rem);
    tail[rem.len()] = 0x80;
    let total = if rem.len() < 56 { 64 } else { 128 };
    tail[total - 8..total].copy_from_slice(&bit_len.to_be_bytes());
    compress_block(&mut h, tail[..64].try_into().unwrap());
    if total == 128 {
        compress_block(&mut h, tail[64..128].try_into().unwrap());
    }

    let mut out = [0u8; 32];
    for i in 0..8 {
        out[4 * i..4 * i + 4].copy_from_slice(&h[i].to_be_bytes());
    }
    out
}

pub fn sha256_hex(msg: &[u8]) -> String {
    const HEX: &[u8; 16] = b"0123456789abcdef";
    let digest = sha256_bytes(msg);
    let mut s = String::with_capacity(64);
    for b in digest {
        s.push(HEX[(b >> 4) as usize] as char);
        s.push(HEX[(b & 0xf) as usize] as char);
    }
    s
}

/// DAG-memoized canonical Merkle SHA-256 hash of a tree in `Arena`.
/// Bit-identical to `lib/crypto/sha256.disp:merkle_hash_tree` and `core/kernel.lock.json`.
pub(crate) fn merkle_hash_tree(arena: &mut Arena, root: u32) -> String {
    let mut memo: FxHashMap<u32, String> = FxHashMap::default();
    let leaf_hex = sha256_hex(b"L");
    let mut stack: Vec<(u32, bool)> = vec![(root, false)];
    while let Some((h, expanded)) = stack.pop() {
        if memo.contains_key(&h) {
            continue;
        }
        let mut budget = i64::MAX;
        let nf = arena.whnf(h, &mut budget).unwrap_or(h);
        match arena.node(nf) {
            Node::Leaf => {
                memo.insert(h, leaf_hex.clone());
                memo.insert(nf, leaf_hex.clone());
            }
            Node::Stem(c) => {
                if expanded {
                    let hc = &memo[&c];
                    let pre = format!("S:{hc}");
                    let digest = sha256_hex(pre.as_bytes());
                    memo.insert(h, digest.clone());
                    memo.insert(nf, digest);
                } else {
                    stack.push((h, true));
                    if !memo.contains_key(&c) {
                        stack.push((c, false));
                    }
                }
            }
            Node::Fork(l, r) => {
                if expanded {
                    let hl = &memo[&l];
                    let hr = &memo[&r];
                    let pre = format!("F:{hl}:{hr}");
                    let digest = sha256_hex(pre.as_bytes());
                    memo.insert(h, digest.clone());
                    memo.insert(nf, digest);
                } else {
                    stack.push((h, true));
                    if !memo.contains_key(&r) {
                        stack.push((r, false));
                    }
                    if !memo.contains_key(&l) {
                        stack.push((l, false));
                    }
                }
            }
            Node::Susp(..) => {
                memo.insert(h, leaf_hex.clone());
            }
        }
    }
    memo[&root].clone()
}
