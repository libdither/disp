"""One distinct instantiation per tag. Common CLI includes --seed."""
from stress_funcs_emitter import GOLDEN, MIX, emit


def shared(edited):
    c = 0x2545F4914F6CDD1D if edited else 0x94D049BB133111EB
    return f"""pub trait Salt {{ fn salt() -> u64; }}
#[inline(never)]
pub fn step<T: Salt>(x: u64) -> u64 {{
    let k = T::salt();
    let a = (x ^ (x >> 13)).wrapping_add(k).wrapping_add({c});
    let b = (a ^ (a << 7)).wrapping_mul(k | 1);
    b ^ (b >> 17)
}}"""


def block(i, k, owner, previous, bad):
    body = f"pub struct Tag{i};"
    if not bad:
        body += f"\nimpl crate::m0::Salt for Tag{i} {{ fn salt() -> u64 {{ {k} }} }}"
    return body, f"    acc = m0::step::<m{owner}::Tag{i}>(acc) ^ (acc << 1).wrapping_add({i});"


if __name__ == "__main__":
    emit(shared, block, multiplier=GOLDEN, offset=MIX)
