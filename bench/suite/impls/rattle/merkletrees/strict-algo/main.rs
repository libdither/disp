const LEAF_SALT: u64 = 0x9E37_79B9_7F4A_7C15;
const NODE_SALT: u64 = 0xD1B5_4A32_D192_ED03;

struct Node {
    hash: u64,
    left: Option<Box<Node>>,
    right: Option<Box<Node>>,
}

#[inline]
fn mix64(mut x: u64) -> u64 {
    x = (x ^ (x >> 30)).wrapping_mul(0xBF58_476D_1CE4_E5B9);
    x = (x ^ (x >> 27)).wrapping_mul(0x94D0_49BB_1331_11EB);
    x ^ (x >> 31)
}

#[inline]
fn node_hash(lh: u64, rh: u64) -> u64 {
    let rot = rh.rotate_left(17);
    mix64(lh ^ rot ^ NODE_SALT)
}

fn build(depth: u32, idx: u64) -> Box<Node> {
    if depth == 0 {
        Box::new(Node {
            hash: mix64(idx ^ LEAF_SALT),
            left: None,
            right: None,
        })
    } else {
        let left = build(depth - 1, idx << 1);
        let right = build(depth - 1, (idx << 1) | 1);
        let hash = node_hash(left.hash, right.hash);
        Box::new(Node {
            hash,
            left: Some(left),
            right: Some(right),
        })
    }
}

fn verify(node: &Node) -> u64 {
    match (&node.left, &node.right) {
        (Some(l), Some(r)) => {
            let lc = verify(l);
            let rc = verify(r);
            if lc == 0 || rc == 0 || node.hash != node_hash(l.hash, r.hash) {
                0
            } else {
                1 + lc + rc
            }
        }
        _ => 1,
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
    println!("{:016x} {}", root.hash, verified);
}
