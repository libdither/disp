"""Instantiate one generic Blood function for each distinct salt type."""
from stress import constant, emit


def shared(edited):
    c = "0x2545f4914f6cdd1d" if edited else "0x94d049bb133111eb"
    return f"""pub trait Salt {{
    fn salt(tag: Self) -> u64
}}

@overflow(wrap)
pub fn step<T: Salt>(acc: u64, tag: T) -> u64 {{
    let s = Salt.salt(tag)
    let a = (acc ^ (acc >> 13)) + s + {c}
    let b = (a ^ (a << 7)) * (s | 1)
    b ^ (b >> 17)
}}
"""


def block(i, module, previous, edit, mask):
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + (edit == "leaf")) % (1 << 64)
    value = constant(salt, mask) if edit != "bad" else '"wrong type"'
    return f"""pub struct Tag_{i} {{}}
impl mod_0.Salt for Tag_{i} {{
    fn salt(tag: Tag_{i}) -> u64 {{ {value} }}
}}
""", f"    acc = mod_0.step(acc, mod_{module}.Tag_{i} {{}}) ^ ((acc << 1) + {i})"


if __name__ == "__main__":
    emit(shared, block)
