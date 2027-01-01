#![forbid(unsafe_code)]

use vstd::prelude::*;

verus! {

const LEAF_SALT: u64 = 0x9E37_79B9_7F4A_7C15;
const NODE_SALT: u64 = 0xD1B5_4A32_D192_ED03;

enum MerkleNode {
    Leaf { hash: u64 },
    Branch { hash: u64, left: Box<MerkleNode>, right: Box<MerkleNode> },
}

pub open spec fn mix64_spec(x0: u64) -> u64 {
    let x1 = (x0 ^ (x0 >> 30u64)).wrapping_mul(0xBF58_476D_1CE4_E5B9u64);
    let x2 = (x1 ^ (x1 >> 27u64)).wrapping_mul(0x94D0_49BB_1331_11EBu64);
    x2 ^ (x2 >> 31u64)
}

spec fn node_hash_spec(lh: u64, rh: u64) -> u64 {
    let rot = (rh << 17u64) | (rh >> 47u64);
    mix64_spec(lh ^ rot ^ NODE_SALT)
}

#[inline]
fn mix64(x0: u64) -> (res: u64)
    ensures res == mix64_spec(x0),
{
    let x1 = (x0 ^ (x0 >> 30u64)).wrapping_mul(0xBF58_476D_1CE4_E5B9u64);
    let x2 = (x1 ^ (x1 >> 27u64)).wrapping_mul(0x94D0_49BB_1331_11EBu64);
    x2 ^ (x2 >> 31u64)
}

#[inline]
fn node_hash(lh: u64, rh: u64) -> (res: u64)
    ensures res == node_hash_spec(lh, rh),
{
    let rot = (rh << 17u64) | (rh >> 47u64);
    mix64(lh ^ rot ^ NODE_SALT)
}

pub open spec fn pow2(k: nat) -> nat
    decreases k,
{
    if k == 0 {
        1nat
    } else {
        2nat * pow2((k - 1) as nat)
    }
}

proof fn lemma_pow2_pos(k: nat)
    ensures pow2(k) >= 1,
    decreases k,
{
    if k > 0 {
        lemma_pow2_pos((k - 1) as nat);
    }
}

proof fn lemma_pow2_mono(a: nat, b: nat)
    requires a <= b,
    ensures pow2(a) <= pow2(b),
    decreases b - a,
{
    if a < b {
        lemma_pow2_mono(a, (b - 1) as nat);
        lemma_pow2_pos((b - 1) as nat);
    }
}

proof fn lemma_pow2_31_bound()
    ensures pow2(31) == 2_147_483_648nat,
{
    assert_by_compute(pow2(31) == 2_147_483_648nat);
}

spec fn hash_of(n: MerkleNode) -> u64 {
    match n {
        MerkleNode::Leaf { hash } => hash,
        MerkleNode::Branch { hash, .. } => hash,
    }
}

#[inline]
fn node_hash_val(n: &MerkleNode) -> (h: u64)
    ensures h == hash_of(*n),
{
    match n {
        MerkleNode::Leaf { hash } => *hash,
        MerkleNode::Branch { hash, .. } => *hash,
    }
}

spec fn valid_merkle(node: MerkleNode) -> bool
    decreases node,
{
    match node {
        MerkleNode::Leaf { .. } => true,
        MerkleNode::Branch { hash, left, right } =>
            valid_merkle(*left)
            && valid_merkle(*right)
            && hash == node_hash_spec(hash_of(*left), hash_of(*right)),
    }
}

spec fn node_count(node: MerkleNode) -> nat
    decreases node,
{
    match node {
        MerkleNode::Leaf { .. } => 1nat,
        MerkleNode::Branch { left, right, .. } => 1nat + node_count(*left) + node_count(*right),
    }
}

proof fn lemma_node_count_pos(node: MerkleNode)
    ensures node_count(node) >= 1,
    decreases node,
{
    match node {
        MerkleNode::Leaf { .. } => {}
        MerkleNode::Branch { left, right, .. } => {
            lemma_node_count_pos(*left);
            lemma_node_count_pos(*right);
        }
    }
}

fn build(depth: u32, idx: u64) -> (node: Box<MerkleNode>)
    requires depth <= 30,
    ensures
        valid_merkle(*node),
        node_count(*node) == pow2((depth as nat) + 1) - 1,
        node_count(*node) < 2_147_483_648nat,
    decreases depth,
{
    let node = if depth == 0 {
        Box::new(MerkleNode::Leaf { hash: mix64(idx ^ LEAF_SALT) })
    } else {
        let left = build(depth - 1, idx << 1u64);
        let right = build(depth - 1, (idx << 1u64) | 1u64);
        let hash = node_hash(node_hash_val(&left), node_hash_val(&right));
        Box::new(MerkleNode::Branch { hash, left, right })
    };
    proof {
        lemma_pow2_pos(depth as nat);
        lemma_pow2_31_bound();
        lemma_pow2_mono((depth as nat) + 1, 31);
    }
    node
}

fn verify(node: &MerkleNode) -> (cnt: u64)
    requires node_count(*node) <= u64::MAX,
    ensures
        valid_merkle(*node) ==> cnt as nat == node_count(*node) && cnt >= 1,
        !valid_merkle(*node) ==> cnt == 0,
    decreases node,
{
    match node {
        MerkleNode::Leaf { .. } => 1u64,
        MerkleNode::Branch { hash, left, right } => {
            let lc = verify(left);
            let rc = verify(right);
            let expected = node_hash(node_hash_val(left), node_hash_val(right));
            if lc == 0 || rc == 0 || *hash != expected {
                0u64
            } else {
                1u64 + lc + rc
            }
        }
    }
}

fn run_merkle(depth: u32) -> (res: (u64, u64))
    requires depth <= 30,
    ensures
        res.1 as nat == pow2((depth as nat) + 1) - 1,
        res.1 >= 1,
{
    let root = build(depth, 0);
    let verified = verify(&root);
    let h = node_hash_val(&root);
    (h, verified)
}

} // verus!

fn main() {
    let depth: u32 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u32>().ok())
        .unwrap_or(10);

    let (root_hash, verified) = run_merkle(depth);
    println!("{:016x} {}", root_hash, verified);
}
