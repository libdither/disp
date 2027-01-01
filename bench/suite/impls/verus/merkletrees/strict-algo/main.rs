#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

const LEAF_SALT: u64 = 0x9E37_79B9_7F4A_7C15;
const NODE_SALT: u64 = 0xD1B5_4A32_D192_ED03;

#[inline]
fn mix64(x0: u64) -> u64 {
    let x1 = (x0 ^ (x0 >> 30u64)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    let x2 = (x1 ^ (x1 >> 27u64)).wrapping_mul(0x94D0_49BB_1331_11EB);
    x2 ^ (x2 >> 31u64)
}

#[inline]
fn node_hash(lh: u64, rh: u64) -> u64 {
    let rot = (rh << 17u64) | (rh >> 47u64);
    mix64(lh ^ rot ^ NODE_SALT)
}

enum MerkleNode {
    Leaf { hash: u64 },
    Branch { hash: u64, left: Box<MerkleNode>, right: Box<MerkleNode> },
}

fn node_hash_val(n: &MerkleNode) -> u64 {
    match n {
        MerkleNode::Leaf { hash } => *hash,
        MerkleNode::Branch { hash, .. } => *hash,
    }
}

fn build(depth: u32, idx: u64) -> (node: Box<MerkleNode>)
    decreases depth,
{
    if depth == 0 {
        Box::new(MerkleNode::Leaf { hash: mix64(idx ^ LEAF_SALT) })
    } else {
        let left = build(depth - 1, idx << 1u64);
        let right = build(depth - 1, (idx << 1u64) | 1u64);
        let hash = node_hash(node_hash_val(&left), node_hash_val(&right));
        Box::new(MerkleNode::Branch { hash, left, right })
    }
}

} // verus!

fn verify(node: &MerkleNode) -> u64 {
    match node {
        MerkleNode::Leaf { .. } => 1,
        MerkleNode::Branch { hash, left, right } => {
            let lc = verify(left);
            let rc = verify(right);
            if lc == 0 || rc == 0 || *hash != node_hash(node_hash_val(left), node_hash_val(right)) {
                0
            } else {
                1 + lc + rc
            }
        }
    }
}

fn main() {
    let depth: u32 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u32>().ok())
        .unwrap_or(10);

    let root = build(depth, 0);
    let verified = verify(&root);
    println!("{:016x} {}", node_hash_val(&root), verified);
}
