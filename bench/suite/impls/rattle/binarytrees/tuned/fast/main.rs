type Pool = Vec<(usize, usize)>;

fn fill(pool: &mut Pool, d: usize) -> usize {
    let children = if d == 0 {
        (0, 0)
    } else {
        (fill(pool, d - 1), fill(pool, d - 1))
    };
    pool.push(children);
    pool.len() - 1
}

fn visit(pool: &Pool, i: usize) -> usize {
    let (l, r) = pool[i];
    if r == 0 {
        1
    } else {
        1 + visit(pool, l) + visit(pool, r)
    }
}

fn build(d: usize) -> Pool {
    let mut pool = Vec::with_capacity((1usize << (d + 1)) - 1);
    fill(&mut pool, d);
    pool
}

fn check(pool: &Pool) -> usize {
    visit(pool, pool.len() - 1)
}
fn main() {
    let n = std::env::args()
        .nth(1)
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(10)
        .max(6);
    println!(
        "stretch tree of depth {}\t check: {}",
        n + 1,
        check(&build(n + 1))
    );
    let long = build(n);
    let mut d = 4;
    while d <= n {
        let count = 1usize << (n - d + 4);
        let mut total = 0usize;
        let mut pool = Vec::with_capacity((1usize << (d + 1)) - 1);
        for _ in 0..count {
            pool.clear();
            let root = fill(&mut pool, d);
            total += visit(&pool, root);
        }
        println!("{}\t trees of depth {}\t check: {}", count, d, total);
        d += 2;
    }
    println!("long lived tree of depth {}\t check: {}", n, check(&long));
}
