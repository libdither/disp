#![forbid(unsafe_code)]

use vstd::prelude::*;

const CAP: usize = 256;
const KEY_SPACE: usize = 512;
const KEY_MASK: u64 = 511;
const NONE: i32 = -1;

const FNV_OFFSET: u64 = 0xCBF2_9CE4_8422_2325;
const FNV_PRIME: u64 = 1_099_511_628_211;
const LCG_A: u64 = 6_364_136_223_846_793_005;
const LCG_C: u64 = 1_442_695_040_888_963_407;

verus! {

#[inline]
fn next_key(state: u64) -> (key: usize)
    ensures key < 512,
{
    let k = (state >> 16u64) & 511u64;
    assert(k < 512u64) by(bit_vector)
        requires k == ((state >> 16u64) & 511u64);
    k as usize
}

} // verus!

#[derive(Clone, Copy)]
struct Node {
    key: u16,
    val: u32,
    prev: i32,
    next: i32,
}

struct LruCache {
    nodes: [Node; CAP],
    key_to_node: [i32; KEY_SPACE],
    head: i32,
    tail: i32,
    size: usize,
    evictions: u64,
}

impl LruCache {
    fn new() -> Self {
        Self {
            nodes: [Node {
                key: 0,
                val: 0,
                prev: NONE,
                next: NONE,
            }; CAP],
            key_to_node: [NONE; KEY_SPACE],
            head: NONE,
            tail: NONE,
            size: 0,
            evictions: 0,
        }
    }

    #[inline]
    fn move_to_front(&mut self, idx: i32) {
        if idx == self.head {
            return;
        }
        let u = idx as usize;
        let prev = self.nodes[u].prev;
        let next = self.nodes[u].next;

        if prev != NONE {
            self.nodes[prev as usize].next = next;
        }
        if next != NONE {
            self.nodes[next as usize].prev = prev;
        } else {
            self.tail = prev;
        }

        self.nodes[u].prev = NONE;
        self.nodes[u].next = self.head;
        if self.head != NONE {
            self.nodes[self.head as usize].prev = idx;
        }
        self.head = idx;
        if self.tail == NONE {
            self.tail = idx;
        }
    }

    #[inline]
    fn push_front(&mut self, idx: i32) {
        let u = idx as usize;
        self.nodes[u].prev = NONE;
        self.nodes[u].next = self.head;
        if self.head != NONE {
            self.nodes[self.head as usize].prev = idx;
        }
        self.head = idx;
        if self.tail == NONE {
            self.tail = idx;
        }
    }

    #[inline]
    fn get(&mut self, key: usize) -> Option<u32> {
        let idx = self.key_to_node[key];
        if idx == NONE {
            return None;
        }
        let val = self.nodes[idx as usize].val;
        self.move_to_front(idx);
        Some(val)
    }

    #[inline]
    fn put(&mut self, key: usize, val: u32) {
        let idx = self.key_to_node[key];
        if idx != NONE {
            self.nodes[idx as usize].val = val;
            self.move_to_front(idx);
            return;
        }
        if self.size < CAP {
            let new_idx = self.size as i32;
            self.size += 1;
            self.nodes[new_idx as usize] = Node {
                key: key as u16,
                val,
                prev: NONE,
                next: NONE,
            };
            self.key_to_node[key] = new_idx;
            self.push_front(new_idx);
        } else {
            let evict_idx = self.tail;
            let old_key = self.nodes[evict_idx as usize].key as usize;
            self.key_to_node[old_key] = NONE;
            self.evictions += 1;
            self.nodes[evict_idx as usize].key = key as u16;
            self.nodes[evict_idx as usize].val = val;
            self.key_to_node[key] = evict_idx;
            self.move_to_front(evict_idx);
        }
    }
}

fn main() {
    let n: u64 = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<u64>().ok())
        .unwrap_or(2000);

    let mut cache = LruCache::new();
    let mut state: u64 = 0x1234_5678_9ABC_DEF0;
    let mut checksum: u64 = FNV_OFFSET;
    let mut hits: u64 = 0;
    let mut misses: u64 = 0;

    let _ = KEY_MASK;
    for step in 0..n {
        state = state.wrapping_mul(LCG_A).wrapping_add(LCG_C);
        let op = (state >> 32) % 10;
        let key = next_key(state);
        if op < 6 {
            if let Some(val) = cache.get(key) {
                hits += 1;
                checksum = (checksum ^ (val as u64)).wrapping_mul(FNV_PRIME);
            } else {
                misses += 1;
                checksum = (checksum ^ ((key as u64) + 1)).wrapping_mul(FNV_PRIME);
            }
        } else {
            let val = (((state >> 8) ^ step) & 0xFFFF_FFFF) as u32;
            cache.put(key, val);
        }
    }

    let mut cur = cache.head;
    while cur != NONE {
        let node = &cache.nodes[cur as usize];
        let mixed = ((node.key as u64) << 32) | (node.val as u64);
        checksum = (checksum ^ mixed).wrapping_mul(FNV_PRIME);
        cur = node.next;
    }

    println!(
        "{} {} {} {} {:016x}",
        hits, misses, cache.evictions, cache.size, checksum
    );
}
