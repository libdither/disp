#![forbid(unsafe_code)]
use std::io::{self, Read, Write};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    if s.is_empty() { return; }
    let mut out = String::new();
    for line in s.lines() {
        for ch in line.chars().rev() { out.push(ch); }
        out.push('\n');
    }
    io::stdout().write_all(out.as_bytes()).unwrap();
}
