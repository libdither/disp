use std::{cmp::Reverse, collections::BinaryHeap};

fn tarjan(edges: &[Vec<(usize, u64)>]) -> (usize, usize) {
    let n = edges.len();
    let mut index = vec![0; n];
    let mut low = vec![0; n];
    let mut active = vec![false; n];
    let mut stack = Vec::new();
    let mut frames = Vec::new();
    let (mut count, mut largest, mut clock) = (0, 0, 0);
    for root in 0..n {
        if index[root] != 0 {
            continue;
        }
        frames.push((root, 0));
        while let Some(&(u, pos)) = frames.last() {
            if pos == 0 {
                clock += 1;
                index[u] = clock;
                low[u] = clock;
                active[u] = true;
                stack.push(u);
            }
            if let Some(&(v, _)) = edges[u].get(pos) {
                frames.last_mut().unwrap().1 += 1;
                if index[v] == 0 {
                    frames.push((v, 0));
                } else if active[v] {
                    low[u] = low[u].min(index[v]);
                }
                continue;
            }
            frames.pop();
            if let Some(&(p, _)) = frames.last() {
                low[p] = low[p].min(low[u]);
            }
            if low[u] == index[u] {
                count += 1;
                let start = stack.len();
                loop {
                    let v = stack.pop().unwrap();
                    active[v] = false;
                    if v == u {
                        break;
                    }
                }
                largest = largest.max(start - stack.len());
            }
        }
    }
    (count, largest)
}
fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .map(|s| s.parse().unwrap())
        .unwrap_or(2000);
    let mut state = 0x123456789abcdef0u64;
    let mut draw = || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state
    };
    let mut edges = vec![Vec::new(); n];
    for _ in 0..3 * n {
        let u = (draw() % n as u64) as usize;
        let v = (draw() % n as u64) as usize;
        edges[u].push((v, draw() % 1000 + 1));
    }
    let (count, largest) = tarjan(&edges);
    let mut dist = vec![u64::MAX; n];
    dist[0] = 0;
    let mut heap = BinaryHeap::from([Reverse((0u64, 0usize))]);
    let (mut reachable, mut sum) = (0, 0u64);
    while let Some(Reverse((d, u))) = heap.pop() {
        if dist[u] != d {
            continue;
        }
        reachable += 1;
        sum = sum.wrapping_add(d);
        for &(v, weight) in &edges[u] {
            if d + weight < dist[v] {
                dist[v] = d + weight;
                heap.push(Reverse((dist[v], v)));
            }
        }
    }
    println!("{count} {largest} {reachable} {sum:016x}");
}
