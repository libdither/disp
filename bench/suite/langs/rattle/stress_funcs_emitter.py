"""Shared module layout and seeded constants for Rattle compile workloads."""
import argparse
import json
import os
from pathlib import Path

MASK = (1 << 64) - 1
GOLDEN = 0x9E3779B97F4A7C15
MIX = 0xBF58476D1CE4E5B9


def emit(shared, block, *, initial="seed", multiplier=17, offset=3):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", "--scale", type=int, required=True)
    parser.add_argument("--modules", type=int, default=4)
    parser.add_argument("--out-dir", "--out", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=os.getenv("DISP_STRESS_SEED", "0"))
    args = parser.parse_args()
    n, modules = max(1, args.funcs), max(1, args.modules)
    out = args.out_dir.resolve()
    out.mkdir(parents=True, exist_ok=True)
    parts = [[shared(args.edit == "shared")]] + [[] for _ in range(modules - 1)]
    main = [f"mod m{i};" for i in range(modules)]
    main += ["fn main() {",
             "    let seed = std::env::args().nth(1).and_then(|s| s.parse::<u64>().ok()).unwrap_or(1);",
             f"    let mut acc: u64 = {initial};"]
    previous = None
    for i in range(n):
        owner = ((i + 1) * modules - 1) // n
        value = (multiplier * i + offset + (args.edit == "leaf" and i == n - 1)) & MASK
        # Vary the compilation input while preserving the oracle's runtime semantics.
        mask = (args.seed * (GOLDEN + 2 * i)) & MASK
        literal = f"(0x{value ^ mask:016x}u64 ^ 0x{mask:016x}u64)" if mask else f"{value}u64"
        body, call = block(i, literal, owner, previous, args.edit == "bad" and i == n - 1)
        parts[owner].append(body)
        main.append(call)
        previous = owner
    main.extend(['    println!("{:016x}", acc);', "}"])
    files = {out / "main.rs": main}
    files.update({out / f"m{i}.rs": lines for i, lines in enumerate(parts)})
    loc = 0
    for path, lines in files.items():
        text = "\n".join(lines) + "\n"
        loc += sum(bool(line.strip()) for line in text.splitlines())
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    print(json.dumps(dict(entry=str(out / "main.rs"), sources=list(map(str, files)),
                          funcs=n, modules=modules, loc=loc)))


def shared(edited):
    c = MIX if edited else GOLDEN
    return f"""pub fn mix(x: u64, k: u64) -> u64 {{
    let a = (x ^ (x >> 13)).wrapping_add(k).wrapping_add({c});
    let b = (a ^ (a << 7)).wrapping_add(k.wrapping_mul(3).wrapping_add(1));
    b ^ (b >> 17)
}}"""


def block(i, k, owner, previous, bad):
    if bad:
        k = '"bad argument"'
    body = f"""pub fn f{i}(x: u64) -> u64 {{
    let a = crate::m0::mix(x, {k});
    let b = (a ^ (a >> 11)).wrapping_add({31*i + 7});
    let c = if b & 1 == 0 {{
        b.wrapping_add({13*i + 5}) ^ (b << 5)
    }} else {{
        (b ^ {29*i + 11}).wrapping_add(b >> 3)
    }};
    c ^ (c >> 19)
}}"""
    return body, f"    acc = m{owner}::f{i}(acc) ^ (acc << 1).wrapping_add({i});"


if __name__ == "__main__":
    emit(shared, block)
