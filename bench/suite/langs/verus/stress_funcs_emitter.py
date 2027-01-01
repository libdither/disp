#!/usr/bin/env python
"""Verus stress emitter for tasks/scale_funcs."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
SHARED_C_NORMAL = 0x9E3779B97F4A7C15
SHARED_C_EDITED = 0xBF58476D1CE4E5B9


def resolve_seed(cli_seed: int | None) -> int:
    if cli_seed is not None:
        return cli_seed
    raw = os.environ.get("DISP_STRESS_SEED", "").strip()
    if raw:
        try:
            return int(raw)
        except ValueError:
            return 0
    return 0


def seed_mask(seed: int, idx: int) -> int:
    if seed == 0:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return (x ^ (x >> 29)) & M64


def u64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"{v}_u64"
    return f"(0x{v ^ mask:016x}_u64 ^ 0x{mask:016x}_u64)"


def write_if_changed(path: Path, content: str) -> None:
    if path.exists() and path.read_text(encoding="utf-8") == content:
        return
    path.write_text(content, encoding="utf-8")


def emit_mod(m: int, lo: int, hi: int, n_funcs: int, edit: str, is_last: bool, seed: int) -> str:
    lines: list[str] = []
    if m == 0:
        c = SHARED_C_EDITED if edit == "shared" else SHARED_C_NORMAL
        lines.extend([
            "pub fn shared_mix(x: u64, k: u64) -> u64 {",
            f"    let a = (x ^ (x >> 13)).wrapping_add(k).wrapping_add(0x{c:016x}_u64);",
            "    let b = (a ^ (a << 7)).wrapping_add(k.wrapping_mul(3).wrapping_add(1));",
            "    b ^ (b >> 17)",
            "}",
            "",
        ])
    elif lo < hi:
        lines.extend(["use crate::mod_0::shared_mix;", ""])

    for i in range(lo, hi):
        extra = 1 if (edit == "leaf" and i == n_funcs - 1) else 0
        mask = seed_mask(seed, i)
        k0 = (i * 17 + 3 + extra) & M64
        k1 = (i * 31 + 7) & M64
        k2 = (i * 13 + 5) & M64
        k3 = (i * 29 + 11) & M64
        lines.append(f"pub fn fn_{i}(x: u64) -> u64 {{")
        if is_last and edit == "bad" and i == n_funcs - 1:
            lines.append('    let bad_edit: u64 = "intentional_compile_error";')
            lines.append("    bad_edit")
        else:
            lines.extend([
                f"    let v0 = shared_mix(x, {u64_lit(k0, mask)});",
                f"    let v1 = (v0 ^ (v0 >> 11)).wrapping_add({k1}_u64);",
                "    let v2 = if (v1 & 1) == 0 {",
                f"        v1.wrapping_add({k2}_u64) ^ (v1 << 5)",
                "    } else {",
                f"        (v1 ^ {k3}_u64).wrapping_add(v1 >> 3)",
                "    };",
                "    v2 ^ (v2 >> 19)",
            ])
        lines.append("}")
        lines.append("")

    return "\n".join(lines)


def emit_main(n_funcs: int, n_mods: int) -> str:
    lines: list[str] = [
        "#![forbid(unsafe_code)]",
        "#[allow(unused_imports)]",
        "use vstd::prelude::*;",
        "",
    ]
    for m in range(n_mods):
        lines.append(f"mod mod_{m};")
    lines.extend([
        "",
        "fn main() {",
        "    let seed: u64 = std::env::args()",
        "        .nth(1)",
        "        .filter(|s| !s.is_empty())",
        "        .and_then(|s| s.parse::<u64>().ok())",
        "        .unwrap_or(1);",
        "    let mut acc: u64 = seed;",
    ])
    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        for i in range(lo, hi):
            lines.append(f"    acc = mod_{m}::fn_{i}(acc) ^ (acc << 1).wrapping_add({i}_u64);")
    lines.extend([
        '    println!("{:016x}", acc);',
        "}",
        "",
    ])
    return "\n".join(lines)


def count_loc(texts: list[str]) -> int:
    return sum(1 for text in texts for ln in text.splitlines() if ln.strip())


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Verus scale_funcs benchmark sources.")
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()

    n_funcs = max(1, args.funcs)
    n_mods = max(1, args.modules)
    seed = resolve_seed(args.seed)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    for old in out_dir.glob("mod_*.rs"):
        try:
            idx = int(old.stem.split("_", 1)[1])
            if idx >= n_mods:
                old.unlink()
        except (ValueError, OSError):
            pass

    sources: list[str] = []
    texts: list[str] = []

    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        mod_path = out_dir / f"mod_{m}.rs"
        content = emit_mod(m, lo, hi, n_funcs, args.edit, is_last=(m == n_mods - 1), seed=seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        texts.append(content)

    entry_path = out_dir / "main.rs"
    main_content = emit_main(n_funcs, n_mods)
    write_if_changed(entry_path, main_content)
    sources.insert(0, str(entry_path))
    texts.insert(0, main_content)

    manifest = {
        "entry": str(entry_path),
        "sources": sources,
        "funcs": n_funcs,
        "modules": n_mods,
        "loc": count_loc(texts),
    }
    print(json.dumps(manifest))


if __name__ == "__main__":
    main()
