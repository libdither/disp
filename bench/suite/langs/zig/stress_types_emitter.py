#!/usr/bin/env python
"""Zig stress emitter for tasks/scale_types (Zig 0.17.x stdlib)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
COMBINE_C_NORMAL = 0x9E3779B97F4A7C15
COMBINE_C_SHARED = 0xBF58476D1CE4E5B9


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return str(v)
    return f"(@as(u64, 0x{v ^ mask:016x}) ^ @as(u64, 0x{mask:016x}))"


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
    seed: int = 0,
) -> str:
    lines: list[str] = []
    if m == 0:
        c = COMBINE_C_SHARED if edit == "shared" else COMBINE_C_NORMAL
        lines.extend([
            "pub const NodeBase = struct {",
            "    a: u64,",
            "    b: u64,",
            "};",
            "",
            "pub fn combine(x: NodeBase, k: u64) NodeBase {",
            f"    const na: u64 = ((x.a ^ (x.b >> 11)) +% k) +% 0x{c:016x};",
            "    const nb: u64 = (x.b ^ (na << 5)) +% ((k *% 3) +% 1);",
            "    return .{",
            "        .a = na ^ (na >> 17),",
            "        .b = nb ^ (nb >> 19),",
            "    };",
            "}",
            "",
        ])
    elif lo < hi:
        lines.append('const mod_0 = @import("mod_0.zig");')
        if lo > 0:
            prev_m = owner_mod[lo - 1]
            if prev_m != m and prev_m != 0:
                lines.append(f'const mod_{prev_m} = @import("mod_{prev_m}.zig");')
        lines.append("")

    node_ty = "NodeBase" if m == 0 else "mod_0.NodeBase"
    combine_fn = "combine" if m == 0 else "mod_0.combine"

    for i in range(lo, hi):
        extra = 1 if (edit == "leaf" and i == n_funcs - 1) else 0
        mask = seed_mask(seed, i)
        k = (i * 17 + 3 + extra) & M64
        k_expr = u64_lit(k, mask)
        is_bad = is_last and edit == "bad" and i == n_funcs - 1
        lines.extend([
            f"pub const Rec_{i} = struct {{",
            f"    inner: {node_ty},",
            "};",
        ])
        if is_bad:
            lines.extend([
                "const WrongRec = struct {",
                f"    inner: {node_ty},",
                "};",
            ])
        if i == 0:
            lines.append("pub fn lift_0(seed: u64) Rec_0 {")
            lines.append(f"    const base0: {node_ty} = .{{ .a = seed, .b = seed ^ 0x5555555555555555 }};")
            if is_bad:
                lines.append(f"    return WrongRec{{ .inner = {combine_fn}(base0, {k_expr}) }};")
            else:
                lines.append(f"    return .{{ .inner = {combine_fn}(base0, {k_expr}) }};")
            lines.extend(["}", ""])
        else:
            prev_m = owner_mod[i - 1]
            prev_ty = f"Rec_{i - 1}" if prev_m == m else f"mod_{prev_m}.Rec_{i - 1}"
            lines.append(f"pub fn lift_{i}(prev: {prev_ty}) Rec_{i} {{")
            if is_bad:
                lines.append(f"    return WrongRec{{ .inner = {combine_fn}(prev.inner, {k_expr}) }};")
            else:
                lines.append(f"    return .{{ .inner = {combine_fn}(prev.inner, {k_expr}) }};")
            lines.extend(["}", ""])

    return "\n".join(lines)


def emit_main(n_funcs: int, n_mods: int, owner_mod: list[int]) -> str:
    lines: list[str] = ['const std = @import("std");', ""]
    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        if lo < hi:
            lines.append(f'const mod_{m} = @import("mod_{m}.zig");')
    lines.extend([
        "",
        "pub fn main(init: std.process.Init.Minimal) !void {",
        "    var seed: u64 = 1;",
        "    var args = init.args.iterate();",
        "    _ = args.skip();",
        "    if (args.next()) |arg| {",
        "        if (arg.len > 0) {",
        "            seed = std.fmt.parseInt(u64, arg, 10) catch 1;",
        "        }",
        "    }",
        "    var acc: u64 = 0;",
    ])
    for i in range(n_funcs):
        om = owner_mod[i]
        if i == 0:
            lines.append(f"    const r_0: mod_{om}.Rec_0 = mod_{om}.lift_0(seed);")
        else:
            lines.append(f"    const r_{i}: mod_{om}.Rec_{i} = mod_{om}.lift_{i}(r_{i - 1});")
        lines.append(
            f"    acc = ((acc << 3) | (acc >> 61)) ^ (r_{i}.inner.a ^ ((r_{i}.inner.b << 1) +% {i}));"
        )
    lines.extend([
        "    var buf: [64]u8 = undefined;",
        "    const io = std.Io.Threaded.global_single_threaded.io();",
        "    var w = std.Io.File.stdout().writerStreaming(io, &buf);",
        "    const out = &w.interface;",
        '    try out.print("{x:0>16}\\n", .{acc});',
        "    try out.flush();",
        "}",
        "",
    ])
    return "\n".join(lines)


def count_loc(texts: list[str]) -> int:
    return sum(1 for text in texts for ln in text.splitlines() if ln.strip())


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Zig scale_types benchmark sources.")
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, default=4)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n_funcs = max(1, args.funcs)
    n_mods = max(1, args.modules)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    for old in out_dir.glob("mod_*.zig"):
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
        mod_path = out_dir / f"mod_{m}.zig"
        content = emit_mod(m, lo, hi, n_funcs, owner_mod, args.edit, is_last=(m == n_mods - 1), seed=seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        texts.append(content)

    entry_path = out_dir / "main.zig"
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
