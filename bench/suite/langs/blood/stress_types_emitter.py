"""Emit a cross-module chain of nominal Blood records."""
from stress import constant, emit


def shared(edited):
    c = "0xbf58476d1ce4e5b9" if edited else "0x9e3779b97f4a7c15"
    return f"""pub struct NodeBase {{ a: u64, b: u64 }}

@overflow(wrap)
pub fn combine(x: NodeBase, k: u64) -> NodeBase {{
    let a = (x.a ^ (x.b >> 11)) + k + {c}
    let b = (x.b ^ (a << 5)) + k * 3 + 1
    NodeBase {{ a: a ^ (a >> 17), b: b ^ (b >> 19) }}
}}
"""


def block(i, module, previous, edit, mask):
    k = constant(i * 17 + 3 + (edit == "leaf"), mask)
    arg = f"prev: mod_{previous}.Rec_{i - 1}" if i else "seed: u64"
    base = "prev.inner" if i else "mod_0.NodeBase { a: seed, b: seed ^ 0x5555555555555555 }"
    result = f"mod_0.combine({base}, {k})"
    if edit != "bad":
        result = f"Rec_{i} {{ inner: {result} }}"
    value = f"r_{i - 1}" if i else "seed"
    init = "" if i else "    acc = 0\n"
    return f"""pub struct Rec_{i} {{ inner: mod_0.NodeBase }}
pub fn lift_{i}({arg}) -> Rec_{i} {{
    {result}
}}
""", f"""{init}    let r_{i} = mod_{module}.lift_{i}({value})
    acc = ((acc << 3) | (acc >> 61)) ^ (r_{i}.inner.a ^ ((r_{i}.inner.b << 1) + {i}))"""


if __name__ == "__main__":
    emit(shared, block)
