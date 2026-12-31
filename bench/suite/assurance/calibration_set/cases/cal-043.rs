#![forbid(unsafe_code)]
use std::collections::BTreeMap;
use std::io::{self, Read};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    let mut m: BTreeMap<char, usize> = BTreeMap::new();
    for ch in s.chars() { *m.entry(ch).or_insert(0) += 1; }
    for (k, v) in m { println!("{}:{}", k, v); }
}
