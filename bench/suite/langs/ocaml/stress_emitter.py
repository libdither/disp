#!/usr/bin/env python
"""Parametric OCaml compile-stress emitter for `scale_funcs`."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
CHUNK_SIZE = 64


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & 0x7FFFFFFF) or 1


def i64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:x}L"
    return f"(Int64.logxor 0x{v ^ mask:x}L 0x{mask:x}L)"


def write_if_changed(path: Path, content: str) -> None:
    if path.is_file():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition(n: int, m: int) -> list[tuple[int, int]]:
    base = n // m
    rem = n % m
    ranges: list[tuple[int, int]] = []
    cur = 0
    for idx in range(m):
        cnt = base + (1 if idx < rem else 0)
        ranges.append((cur, cur + cnt))
        cur += cnt
    return ranges


def render_module(mod_idx: int, start: int, end: int, n: int, m: int, edit: str, seed: int = 0) -> str:
    lines: list[str] = []
    if mod_idx == 0:
        c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15
        lines.extend(
            [
                "let shared_mix (x : int64) (k : int64) : int64 =",
                f"  let a = Int64.add (Int64.add (Int64.logxor x (Int64.shift_right_logical x 13)) k) 0x{c:x}L in",
                "  let b = Int64.add (Int64.logxor a (Int64.shift_left a 7)) (Int64.add (Int64.mul k 3L) 1L) in",
                "  Int64.logxor b (Int64.shift_right_logical b 17)",
                "",
            ]
        )

    mix_ref = "shared_mix" if mod_idx == 0 else "Mod_0.shared_mix"
    for i in range(start, end):
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        k0 = (i * 17 + 3 + extra) & M64
        k1 = (i * 31 + 7) & M64
        k2 = (i * 13 + 5) & M64
        k3 = (i * 29 + 11) & M64
        lines.extend(
            [
                f"let fn_{i} (x : int64) : int64 =",
                f"  let v0 = {mix_ref} x {i64_lit(k0, mask)} in",
                f"  let v1 = Int64.add (Int64.logxor v0 (Int64.shift_right_logical v0 11)) 0x{k1:x}L in",
                "  let v2 =",
                "    if Int64.logand v1 1L = 0L then",
                f"      Int64.logxor (Int64.add v1 0x{k2:x}L) (Int64.shift_left v1 5)",
                "    else",
                f"      Int64.add (Int64.logxor v1 0x{k3:x}L) (Int64.shift_right_logical v1 3)",
                "  in",
                "  Int64.logxor v2 (Int64.shift_right_logical v2 19)",
                "",
            ]
        )

    if edit == "bad" and mod_idx == m - 1:
        lines.extend(
            [
                'let bad_type_error : int64 = "intentional_compile_error"',
                "",
            ]
        )

    if not lines:
        lines.append("let () = ()\n")
        return "".join(lines)
    return "\n".join(lines) + "\n"


def render_main(ranges: list[tuple[int, int]], n: int) -> str:
    owner: list[int] = [0] * n
    for mod_idx, (start, end) in enumerate(ranges):
        for i in range(start, end):
            owner[i] = mod_idx

    lines: list[str] = [
        "let parse_u64 (s : string) : int64 =",
        "  let len = String.length s in",
        "  let acc = ref 0L in",
        "  for i = 0 to len - 1 do",
        "    let c = Char.code s.[i] - 48 in",
        "    if c >= 0 && c <= 9 then",
        "      acc := Int64.add (Int64.mul !acc 10L) (Int64.of_int c)",
        "  done;",
        "  !acc",
        "",
    ]

    chunks: list[int] = []
    for c_start in range(0, n, CHUNK_SIZE):
        c_end = min(n, c_start + CHUNK_SIZE)
        cid = len(chunks)
        chunks.append(cid)
        lines.append(f"let run_chunk_{cid} (init : int64) : int64 =")
        lines.append("  let acc = ref init in")
        for i in range(c_start, c_end):
            m_idx = owner[i]
            lines.append(
                f"  acc := Int64.logxor (Mod_{m_idx}.fn_{i} !acc) (Int64.add (Int64.shift_left !acc 1) 0x{i:x}L);"
            )
        lines.append("  !acc")
        lines.append("")

    lines.extend(
        [
            "let () =",
            "  let seed = if Array.length Sys.argv > 1 then parse_u64 Sys.argv.(1) else 1L in",
            "  let acc = ref seed in",
        ]
    )
    for cid in chunks:
        lines.append(f"  acc := run_chunk_{cid} !acc;")
    lines.append('  Printf.printf "%016Lx\\n" !acc')
    return "\n".join(lines) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser(description="OCaml scale_funcs stress emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, required=True)
    ap.add_argument("--out-dir", required=True)
    ap.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()

    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n = max(1, args.funcs)
    m = max(1, args.modules)
    out_dir = Path(args.out_dir).resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    ranges = partition(n, m)
    sources: list[Path] = []
    total_loc = 0

    for mod_idx, (start, end) in enumerate(ranges):
        src = render_module(mod_idx, start, end, n, m, args.edit, seed)
        mod_path = out_dir / f"mod_{mod_idx}.ml"
        write_if_changed(mod_path, src)
        sources.append(mod_path)
        total_loc += src.count("\n")

    main_src = render_main(ranges, n)
    main_path = out_dir / "main.ml"
    write_if_changed(main_path, main_src)
    sources.append(main_path)
    total_loc += main_src.count("\n")

    print(
        json.dumps(
            {
                "entry": str(main_path),
                "sources": [str(p) for p in sources],
                "funcs": n,
                "modules": m,
                "loc": total_loc,
            }
        )
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
