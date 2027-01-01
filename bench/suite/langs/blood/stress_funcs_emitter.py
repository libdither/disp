"""Emit independent Blood functions sharing a mixer."""
from stress import constant, emit


def shared(edited):
    c = "0xbf58476d1ce4e5b9" if edited else "0x9e3779b97f4a7c15"
    return f"""@overflow(wrap)
pub fn mix(x: u64, k: u64) -> u64 {{
    let a = (x ^ (x >> 13)) + k + {c}
    let b = (a ^ (a << 7)) + k * 3 + 1
    b ^ (b >> 17)
}}
"""


def block(i, module, previous, edit, mask):
    k = constant(i * 17 + 3 + (edit == "leaf"), mask)
    if edit == "bad":
        k = '"wrong type"'
    return f"""@overflow(wrap)
pub fn f_{i}(x: u64) -> u64 {{
    let a = mod_0.mix(x, {k})
    let b = (a ^ (a >> 11)) + {i * 31 + 7}
    let c = if (b & 1) == 0 {{
        (b + {i * 13 + 5}) ^ (b << 5)
    }} else {{
        (b ^ {i * 29 + 11}) + (b >> 3)
    }}
    c ^ (c >> 19)
}}
""", f"    acc = mod_{module}.f_{i}(acc) ^ ((acc << 1) + {i})"


if __name__ == "__main__":
    emit(shared, block)
