"""A chain of distinct record types. Common CLI includes --seed."""
from stress_funcs_emitter import GOLDEN, MIX, emit


def shared(edited):
    c = MIX if edited else GOLDEN
    return f"""pub struct Pair(pub u64, pub u64);
pub fn combine(x: Pair, k: u64) -> Pair {{
    let a = (x.0 ^ (x.1 >> 11)).wrapping_add(k).wrapping_add({c});
    let b = (x.1 ^ (a << 5)).wrapping_add(k.wrapping_mul(3).wrapping_add(1));
    Pair(a ^ (a >> 17), b ^ (b >> 19))
}}"""


def block(i, k, owner, previous, bad):
    ty = f"crate::m{previous}::Rec{i-1}" if i else "u64"
    value = "prev.0" if i else "crate::m0::Pair(prev, prev ^ 0x5555555555555555)"
    result = "crate::m0::Pair" if bad else f"Rec{i}"
    body = f"""pub struct Rec{i}(pub crate::m0::Pair);
pub fn lift{i}(prev: {ty}) -> {result} {{
    Rec{i}(crate::m0::combine({value}, {k}))
}}"""
    arg = f"r{i-1}" if i else "seed"
    call = f"""    let r{i} = m{owner}::lift{i}({arg});
    acc = acc.rotate_left(3) ^ r{i}.0.0 ^ (r{i}.0.1 << 1).wrapping_add({i});"""
    return body, call


if __name__ == "__main__":
    emit(shared, block, initial="0")
