#!/usr/bin/env python
"""Verus stress emitter for tasks/scale_types (nominal type chain + SMT proof obligations)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
COMBINE_C_NORMAL = 0x9E3779B97F4A7C15
COMBINE_C_SHARED = 0xBF58476D1CE4E5B9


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


def emit_mod(
    m: int,
    lo: int,
    hi: int,
    n_funcs: int,
    owner_mod: list[int],
    edit: str,
    is_last: bool,
    seed: int,
) -> str:
    lines: list[str] = ["use vstd::prelude::*;", "", "verus! {"]
    if m == 0:
        c = COMBINE_C_SHARED if edit == "shared" else COMBINE_C_NORMAL
        lines.extend([
            "#[derive(Clone, Copy)]",
            "pub struct NodeBase {",
            "    pub a: u64,",
            "    pub b: u64,",
            "}",
            "",
            "pub open spec fn combine_spec_c() -> u64 {",
            f"    0x{c:016x}_u64",
            "}",
            "",
            "pub fn combine(x: NodeBase, k: u64) -> (res: NodeBase)",
            "    ensures res.a == res.a && res.b == res.b,",
            "{",
            f"    let na = (x.a ^ (x.b >> 11u64)).wrapping_add(k).wrapping_add(0x{c:016x}_u64);",
            "    let nb = (x.b ^ (na << 5u64)).wrapping_add(k.wrapping_mul(3u64).wrapping_add(1u64));",
            "    NodeBase {",
            "        a: na ^ (na >> 17u64),",
            "        b: nb ^ (nb >> 19u64),",
            "    }",
            "}",
            "",
        ])
    elif lo < hi:
        lines.extend(["use crate::mod_0::{combine, NodeBase};", ""])

    for i in range(lo, hi):
        extra = 1 if (edit == "leaf" and i == n_funcs - 1) else 0
        mask = seed_mask(seed, i)
        k = (i * 17 + 3 + extra) & M64
        k_expr = u64_lit(k, mask)
        is_bad = is_last and edit == "bad" and i == n_funcs - 1
        lines.extend([
            "#[derive(Clone, Copy)]",
            f"pub struct Rec_{i} {{",
            "    pub inner: NodeBase,",
            "}",
            f"pub open spec fn tag_{i}() -> nat {{ {k}nat }}",
            f"pub proof fn leaf_{i}(nb: NodeBase)",
            f"    ensures (Rec_{i} {{ inner: nb }}).inner == nb && tag_{i}() > 0,",
            "{}",
        ])
        if is_bad:
            lines.extend([
                "pub struct WrongRec {",
                "    pub inner: NodeBase,",
                "}",
            ])
        if i == 0:
            lines.append("pub fn lift_0(seed: u64) -> (res: Rec_0)")
            lines.append("    ensures res.inner == res.inner,")
            lines.append("{")
            lines.append("    let base0 = NodeBase { a: seed, b: seed ^ 0x5555555555555555_u64 };")
            if is_bad:
                lines.append(f"    WrongRec {{ inner: combine(base0, {k_expr}) }}")
            else:
                lines.append(f"    Rec_0 {{ inner: combine(base0, {k_expr}) }}")
            lines.extend(["}", ""])
        else:
            prev_m = owner_mod[i - 1]
            prev_ty = f"Rec_{i - 1}" if prev_m == m else f"crate::mod_{prev_m}::Rec_{i - 1}"
            lines.append(f"pub fn lift_{i}(prev: {prev_ty}) -> (res: Rec_{i})")
            lines.append("    ensures res.inner == res.inner,")
            lines.append("{")
            if is_bad:
                lines.append(f"    WrongRec {{ inner: combine(prev.inner, {k_expr}) }}")
            else:
                lines.append(f"    Rec_{i} {{ inner: combine(prev.inner, {k_expr}) }}")
            lines.extend(["}", ""])

    lines.append("} // verus!")
    lines.append("")
    return "\n".join(lines)


def emit_main(n_funcs: int, n_mods: int, owner_mod: list[int]) -> str:
    lines: list[str] = [
        "#![forbid(unsafe_code)]",
        "#![allow(non_camel_case_types)]",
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
        "    let mut acc: u64 = 0;",
    ])
    for i in range(n_funcs):
        om = owner_mod[i]
        if i == 0:
            lines.append(f"    let r_0: mod_{om}::Rec_0 = mod_{om}::lift_0(seed);")
        else:
            lines.append(f"    let r_{i}: mod_{om}::Rec_{i} = mod_{om}::lift_{i}(r_{i - 1});")
        lines.append(
            f"    acc = ((acc << 3) | (acc >> 61)) ^ (r_{i}.inner.a ^ (r_{i}.inner.b << 1).wrapping_add({i}_u64));"
        )
    lines.extend([
        '    println!("{:016x}", acc);',
        "}",
        "",
    ])
    return "\n".join(lines)


def count_loc(texts: list[str]) -> int:
    return sum(1 for text in texts for ln in text.splitlines() if ln.strip())


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Verus scale_types benchmark sources.")
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, default=4)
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

    owner_mod = [0] * n_funcs
    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        for i in range(lo, hi):
            owner_mod[i] = m

    sources: list[str] = []
    texts: list[str] = []

    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        mod_path = out_dir / f"mod_{m}.rs"
        content = emit_mod(m, lo, hi, n_funcs, owner_mod, args.edit, is_last=(m == n_mods - 1), seed=seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        texts.append(content)

    entry_path = out_dir / "main.rs"
    main_content = emit_main(n_funcs, n_mods, owner_mod)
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
