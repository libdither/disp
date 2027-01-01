#!/usr/bin/env python
"""Zig stress emitter for tasks/scale_funcs (Zig 0.17.x stdlib)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
SHARED_C_NORMAL = 0x9E3779B97F4A7C15
SHARED_C_EDITED = 0xBF58476D1CE4E5B9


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


def emit_mod(m: int, lo: int, hi: int, n_funcs: int, edit: str, is_last: bool, seed: int = 0) -> str:
    lines: list[str] = []
    if m == 0:
        c = SHARED_C_EDITED if edit == "shared" else SHARED_C_NORMAL
        lines.extend([
            "pub fn shared_mix(x: u64, k: u64) u64 {",
            f"    const a: u64 = (x ^ (x >> 13)) +% k +% 0x{c:016x};",
            "    const b: u64 = (a ^ (a << 7)) +% (k *% 3 +% 1);",
            "    return b ^ (b >> 17);",
            "}",
            "",
        ])
    elif lo < hi:
        lines.append('const mod_0 = @import("mod_0.zig");')
        lines.append("")

    mix_ref = "shared_mix" if m == 0 else "mod_0.shared_mix"
    for i in range(lo, hi):
        extra = 1 if (edit == "leaf" and i == n_funcs - 1) else 0
        mask = seed_mask(seed, i)
        k0 = (i * 17 + 3 + extra) & M64
        k1 = (i * 31 + 7) & M64
        k2 = (i * 13 + 5) & M64
        k3 = (i * 29 + 11) & M64
        lines.append(f"pub fn fn_{i}(x: u64) u64 {{")
        if is_last and edit == "bad" and i == n_funcs - 1:
            lines.append('    const bad_edit: u64 = "intentional_compile_error";')
            lines.append("    return x +% bad_edit;")
        else:
            lines.extend([
                f"    const v0: u64 = {mix_ref}(x, {u64_lit(k0, mask)});",
                f"    const v1: u64 = (v0 ^ (v0 >> 11)) +% {k1};",
                "    const v2: u64 = if ((v1 & 1) == 0)",
                f"        (v1 +% {k2}) ^ (v1 << 5)",
                "    else",
                f"        (v1 ^ {k3}) +% (v1 >> 3);",
                "    return v2 ^ (v2 >> 19);",
            ])
        lines.append("}")
        lines.append("")

    return "\n".join(lines)


def emit_main(n_funcs: int, n_mods: int) -> str:
    lines: list[str] = ['const std = @import("std");', ""]
    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        if lo < hi or m == n_mods - 1:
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
        "    var acc: u64 = seed;",
    ])
    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        for i in range(lo, hi):
            lines.append(f"    acc = mod_{m}.fn_{i}(acc) ^ ((acc << 1) +% {i});")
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
    parser = argparse.ArgumentParser(description="Emit Zig scale_funcs benchmark sources.")
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n_funcs = max(1, args.funcs)
    n_mods = max(1, args.modules)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    sources: list[str] = []
    texts: list[str] = []

    for m in range(n_mods):
        lo = (m * n_funcs) // n_mods
        hi = ((m + 1) * n_funcs) // n_mods
        mod_path = out_dir / f"mod_{m}.zig"
        content = emit_mod(m, lo, hi, n_funcs, args.edit, is_last=(m == n_mods - 1), seed=seed)
        write_if_changed(mod_path, content)
        sources.append(str(mod_path))
        texts.append(content)

    entry_path = out_dir / "main.zig"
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
