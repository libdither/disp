enum Tree {
    Leaf,
    Branch(Box<Tree>, Box<Tree>),
}
fn build(d: usize) -> Box<Tree> {
    Box::new(if d == 0 {
        Tree::Leaf
    } else {
        Tree::Branch(build(d - 1), build(d - 1))
    })
}
fn check(t: &Tree) -> usize {
    match t {
        Tree::Leaf => 1,
        Tree::Branch(a, b) => 1 + check(a) + check(b),
    }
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
        for _ in 0..count {
            total += check(&build(d));
        }
        println!("{}\t trees of depth {}\t check: {}", count, d, total);
        d += 2;
    }
    println!("long lived tree of depth {}\t check: {}", n, check(&long));
}
