#![forbid(unsafe_code)]
use std::io::{self, Read};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    let sum: i128 = s.split_whitespace()
        .map(|t| t.parse::<i128>().unwrap())
        .sum();
    println!("{}", sum);
}
