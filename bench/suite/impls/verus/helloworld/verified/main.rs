#![forbid(unsafe_code)]

use std::io::{self, Write};
use vstd::prelude::*;

verus! {

pub open spec fn expected_greeting() -> Seq<u8> {
    seq![
        b'H', b'e', b'l', b'l', b'o', b' ',
        b'w', b'o', b'r', b'l', b'd', b'!', b'\n'
    ]
}

fn build_greeting() -> (out: Vec<u8>)
    ensures
        out@ == expected_greeting(),
        out.len() == 13,
        out[0] == b'H',
        out[12] == b'\n',
{
    let mut v: Vec<u8> = Vec::with_capacity(13);
    v.push(b'H');
    v.push(b'e');
    v.push(b'l');
    v.push(b'l');
    v.push(b'o');
    v.push(b' ');
    v.push(b'w');
    v.push(b'o');
    v.push(b'r');
    v.push(b'l');
    v.push(b'd');
    v.push(b'!');
    v.push(b'\n');
    assert(v@ =~= expected_greeting());
    v
}

} // verus!

fn main() {
    let bytes = build_greeting();
    let mut out = io::stdout().lock();
    out.write_all(&bytes).unwrap();
}
