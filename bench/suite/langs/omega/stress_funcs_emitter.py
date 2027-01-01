#!/usr/bin/env python
"""Parametric `scale_funcs` compile-stress emitter for Omega v0.1.0."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
CHUNK_SIZE = 16


def write_if_changed(path: Path, text: str) -> None:
    if path.is_file():
        try:
            if path.read_text(encoding="utf-8") == text:
                return
        except OSError:
            pass
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def partition_ranges(n: int, m: int) -> list[tuple[int, int]]:
    return [((idx * n) // m, ((idx + 1) * n) // m) for idx in range(m)]


def seed_delta(seed: int, idx: int, salt: int) -> int:
    if seed == 0:
        return 0
    x = ((seed ^ salt) * 0x9E3779B97F4A7C15 + idx * 0xBF58476D1CE4E5B9) & M64
    return (x ^ (x >> 29)) & M64


def u64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:016x}u64"
    return f"(0x{v ^ mask:016x}u64 ^ 0x{mask:016x}u64)"


def emit(funcs: int, modules: int, out_dir: Path, edit: str, seed: int = 0) -> dict:
    n = max(1, funcs)
    m = max(1, modules)
    out_dir = out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    ranges = partition_ranges(n, m)
    owner_mod: list[int] = [0] * n
    for mod_idx, (lo, hi) in enumerate(ranges):
        for i in range(lo, hi):
            owner_mod[i] = mod_idx

    shared_c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15

    sources: list[Path] = []
    total_loc = 0

    for mod_idx, (lo, hi) in enumerate(ranges):
        lines: list[str] = []
        if mod_idx > 0:
            lines.append("use mod0.omg;")
            lines.append("")
        if mod_idx == 0:
            lines.extend([
                "public machine shared_mix(",
                "    x: u64,",
                "    k: u64",
                ") -> u64",
                "    reaches none {",
                f"    let c: u64 = {u64_lit(shared_c, seed_delta(seed, 0, 0x1111))};",
                "    let a: u64 = (x ^ (x >>% 13u64)) +% k +% c;",
                "    let b: u64 = (a ^ (a <<% 7u64)) +% (k *% 3u64 +% 1u64);",
                "    b ^ (b >>% 17u64)",
                "}",
                "",
            ])

        mix_ref = "shared_mix" if mod_idx == 0 else "|mod0|::shared_mix"
        for i in range(lo, hi):
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            k0 = (i * 17 + 3 + extra) & M64
            k1 = (i * 31 + 7) & M64
            k2 = (i * 13 + 5) & M64
            k3 = (i * 29 + 11) & M64
            lines.extend([
                f"public machine fn_{i}(",
                "    x: u64",
                ") -> u64",
                "    reaches none {",
                f"    let v0: u64 = {mix_ref}(x, {u64_lit(k0, seed_delta(seed, i, 1))});",
                f"    let v1: u64 = (v0 ^ (v0 >>% 11u64)) +% {u64_lit(k1, seed_delta(seed, i, 2))};",
                "    let v2: u64 = match (v1 & 1u64) == 0u64 {",
                f"        true -> (v1 +% {u64_lit(k2, seed_delta(seed, i, 3))}) ^ (v1 <<% 5u64),",
                f"        false -> (v1 ^ {u64_lit(k3, seed_delta(seed, i, 4))}) +% (v1 >>% 3u64)",
                "    };",
                "    v2 ^ (v2 >>% 19u64)",
                "}",
                "",
            ])

        if edit == "bad" and mod_idx == m - 1:
            lines.extend([
                "public machine bad_type_error() -> u64 {",
                '    "compile_error"',
                "}",
                "",
            ])

        text = "\n".join(lines)
        mod_path = out_dir / f"mod{mod_idx}.omg"
        write_if_changed(mod_path, text)
        sources.append(mod_path)
        total_loc += text.count("\n")

    main_lines: list[str] = [f"use mod{mod_idx}.omg;" for mod_idx in range(m)]
    main_lines.extend([
        "use {system}/console/console.omg;",
        "use {system}/arguments/arguments.omg;",
        "use {omega}/language/core/authority/process_authority.omg as streams;",
        "use {omega}/language/core/numeric/numeric_conversion.omg as numeric;",
        "",
        "machine parse_u64(",
        "    buf: @[u8],",
        "    idx: u64,",
        "    acc: u64",
        ") -> u64",
        "    requires idx <= buf.length",
        "    terminates by buf.length - idx",
        "    reaches none {",
        "    transition idx < buf.length {",
        "        false -> acc,",
        "        true -> {",
        "            let b: u8 = buf[idx];",
        "            transition b >= 48u8 && b <= 57u8 {",
        "                true -> parse_u64(buf, idx + 1u64, acc *% 10u64 +% |numeric|::widen_u8_to_u64(b - 48u8)),",
        "                false -> acc",
        "            }",
        "        }",
        "    }",
        "}",
        "",
        "machine hex_char(nib: u64) -> u8",
        "    reaches none {",
        "    transition nib < 10u64 {",
        "        true -> |numeric|::narrow_u64_to_u8_wrapping(48u64 +% nib),",
        "        false -> |numeric|::narrow_u64_to_u8_wrapping(87u64 +% nib)",
        "    }",
        "}",
        "",
        "machine print_hex16(v: u64)",
        "    reaches |streams|::StandardOutput {",
        "    mutable out: [u8; 16];",
        "    fill(@mutable out[..], v, 0u64);",
        "    |console|::Console::write_line(@out[..]);",
        "",
        "    machine fill(buf: @mutable [u8], v: u64, i: u64)",
        "        requires buf.length == 16u64 && i <= 16u64",
        "        terminates by 16u64 - i",
        "        reaches none {",
        "        transition i < 16u64 {",
        "            false -> {},",
        "            true -> {",
        "                let shift: u64 = (15u64 - i) * 4u64;",
        "                let nib: u64 = (v >>% shift) & 15u64;",
        "                buf[i] = hex_char(nib);",
        "                fill(buf, v, i + 1u64)",
        "            }",
        "        }",
        "    }",
        "}",
        "",
    ])

    chunk_names: list[str] = []
    for start in range(0, n, CHUNK_SIZE):
        end = min(n, start + CHUNK_SIZE)
        cname = f"chunk_{len(chunk_names)}"
        chunk_names.append(cname)
        main_lines.append(f"machine {cname}(acc0: u64) -> u64 reaches none {{")
        prev = "acc0"
        for i in range(start, end):
            mod_idx = owner_mod[i]
            nxt = f"a{i}"
            main_lines.append(
                f"    let {nxt}: u64 = |mod{mod_idx}|::fn_{i}({prev}) ^ (({prev} <<% 1u64) +% {i}u64);"
            )
            prev = nxt
        main_lines.append(f"    {prev}")
        main_lines.append("}")
        main_lines.append("")

    level = chunk_names
    lvl_idx = 0
    while len(level) > CHUNK_SIZE:
        next_level: list[str] = []
        for start in range(0, len(level), CHUNK_SIZE):
            group = level[start : start + CHUNK_SIZE]
            sname = f"super_{lvl_idx}_{len(next_level)}"
            next_level.append(sname)
            main_lines.append(f"machine {sname}(acc0: u64) -> u64 reaches none {{")
            prev = "acc0"
            for idx_g, fn_name in enumerate(group):
                nxt = f"s{idx_g}"
                main_lines.append(f"    let {nxt}: u64 = {fn_name}({prev});")
                prev = nxt
            main_lines.append(f"    {prev}")
            main_lines.append("}")
            main_lines.append("")
        level = next_level
        lvl_idx += 1

    main_lines.append("machine run_all(seed: u64) -> u64 reaches none {")
    prev = "seed"
    for idx_g, fn_name in enumerate(level):
        nxt = f"r{idx_g}"
        main_lines.append(f"    let {nxt}: u64 = {fn_name}({prev});")
        prev = nxt
    main_lines.append(f"    {prev}")
    main_lines.append("}")
    main_lines.append("")

    main_lines.extend([
        "public machine main()",
        "    reaches |streams|::StandardOutput + |streams|::ProcessArguments {",
        "    mutable arg_buf: [u8; 64];",
        "    let ar: |arguments|::ArgumentRead = |arguments|::ProcessArgumentReader::read_argument(1u64, @mutable arg_buf[..]);",
        "    let seed: u64 = match ar {",
        "        |arguments|::ArgumentRead::Ok { length } -> match length > 0u64 && length <= 64u64 {",
        "            true -> parse_u64(@arg_buf[0..length], 0u64, 0u64),",
        "            false -> 1u64",
        "        },",
        "        _ -> 1u64",
        "    };",
        "    print_hex16(run_all(seed));",
        "}",
        "",
    ])

    main_text = "\n".join(main_lines)
    main_path = out_dir / "main.omg"
    write_if_changed(main_path, main_text)
    sources.append(main_path)
    total_loc += main_text.count("\n")

    return {
        "entry": str(main_path),
        "sources": [str(p) for p in sources],
        "funcs": n,
        "modules": m,
        "loc": total_loc,
    }


def main() -> int:
    env_seed = int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    ap = argparse.ArgumentParser(description="Omega scale_funcs emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, default=1)
    ap.add_argument("--out-dir", type=Path, required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=env_seed)
    args = ap.parse_args()
    manifest = emit(args.funcs, args.modules, args.out_dir, args.edit, seed=args.seed)
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
