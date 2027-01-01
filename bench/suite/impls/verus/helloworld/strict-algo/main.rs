#![forbid(unsafe_code)]

use std::io::{self, Write};
use vstd::prelude::*;

verus! {

fn greeting_len() -> (n: usize)
    ensures n == 13,
{
    13
}

} // verus!

fn main() {
    let msg = b"Hello world!\n";
    debug_assert_eq!(msg.len(), greeting_len());
    let mut out = io::stdout().lock();
    out.write_all(msg).unwrap();
}
