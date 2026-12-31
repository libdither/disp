#!/usr/bin/env python
"""Emit Swift scale_generics sources."""

from stress_emitter import emit


def shared(changed):
    c = 0x2545F4914F6CDD1D if changed else 0x94D049BB133111EB
    return f"""protocol Salt {{ static func salt() -> UInt64 }}
func step<T: Salt>(_ acc: UInt64, _: T.Type) -> UInt64 {{
    let s = T.salt()
    let a = (acc ^ (acc >> 13)) &+ s &+ 0x{c:x}
    let b = (a ^ (a << 7)) &* (s | 1)
    return b ^ (b >> 17)
}}
"""


def declaration(i, edit):
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + (edit == "leaf")) % (1 << 64)
    kind = "String" if edit == "bad" else "UInt64"
    value = '"bad"' if edit == "bad" else f"0x{salt:x}"
    return f"""struct Tag_{i}: Salt {{
    static func salt() -> {kind} {{ {value} }}
}}
"""


def call(i):
    return f"acc = step(acc, Tag_{i}.self) ^ ((acc << 1) &+ {i})"


if __name__ == "__main__":
    emit(shared, declaration, call)
