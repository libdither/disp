#!/usr/bin/env python
"""Parametric OCaml functor compile-stress emitter for `scale_generics`."""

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
        c = 0x2545F4914F6CDD1D if edit == "shared" else 0x94D049BB133111EB
        lines.extend(
            [
                "module type SALT = sig",
                "  val salt : unit -> int64",
                "end",
                "",
                "module Step (T : SALT) = struct",
                "  let run (acc : int64) : int64 =",
                "    let s = T.salt () in",
                f"    let a = Int64.add (Int64.add (Int64.logxor acc (Int64.shift_right_logical acc 13)) s) 0x{c:x}L in",
                "    let b = Int64.mul (Int64.logxor a (Int64.shift_left a 7)) (Int64.logor s 1L) in",
                "    Int64.logxor b (Int64.shift_right_logical b 17)",
                "end",
                "",
            ]
        )

    salt_sig = "SALT" if mod_idx == 0 else "Mod_0.SALT"
    step_ref = "Step" if mod_idx == 0 else "Mod_0.Step"

    for i in range(start, end):
        extra = 1 if (edit == "leaf" and i == n - 1) else 0
        mask = seed_mask(seed, i)
        salt_i = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
        lines.extend(
            [
                f"module Tag_{i} : {salt_sig} = struct",
                f"  let salt () = {i64_lit(salt_i, mask)}",
                "end",
                f"module Step_{i} = {step_ref}(Tag_{i})",
                "",
            ]
        )

    if edit == "bad" and mod_idx == m - 1:
        lines.extend(
            [
                "module Bad_tag = struct",
                '  let salt () = "intentional_signature_mismatch"',
                "end",
                f"module Bad_step = {step_ref}(Bad_tag)",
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
                f"  acc := Int64.logxor (Mod_{m_idx}.Step_{i}.run !acc) (Int64.add (Int64.shift_left !acc 1) 0x{i:x}L);"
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
    ap = argparse.ArgumentParser(description="OCaml scale_generics stress emitter")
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
