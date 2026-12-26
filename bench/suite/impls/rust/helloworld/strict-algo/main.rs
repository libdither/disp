#![forbid(unsafe_code)]

use std::io::{self, Write};

fn main() {
    let mut out = io::stdout().lock();
    out.write_all(b"Hello world!\n").unwrap();
}
