#!/usr/bin/env python
"""Parametric OCaml nominal type-chain compile-stress emitter for `scale_types`."""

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


def render_module(
    mod_idx: int,
    start: int,
    end: int,
    owner: list[int],
    n: int,
    m: int,
    edit: str,
    seed: int = 0,
) -> str:
    lines: list[str] = []
    if mod_idx == 0:
        c = 0xBF58476D1CE4E5B9 if edit == "shared" else 0x9E3779B97F4A7C15
        lines.extend(
            [
                "type node_base = { a : int64; b : int64 }",
                "",
                "let combine (x : node_base) (k : int64) : node_base =",
                f"  let na = Int64.add (Int64.add (Int64.logxor x.a (Int64.shift_right_logical x.b 11)) k) 0x{c:x}L in",
                "  let nb = Int64.add (Int64.logxor x.b (Int64.shift_left na 5)) (Int64.add (Int64.mul k 3L) 1L) in",
                "  { a = Int64.logxor na (Int64.shift_right_logical na 17);",
                "    b = Int64.logxor nb (Int64.shift_right_logical nb 19) }",
                "",
            ]
        )

    nb_type = "node_base" if mod_idx == 0 else "Mod_0.node_base"
    comb_ref = "combine" if mod_idx == 0 else "Mod_0.combine"

    for i in range(start, end):
        lines.append(f"type rec_{i} = Rec_{i} of {nb_type}")
        mask = seed_mask(seed, i)
        if i == 0:
            extra = 1 if (edit == "leaf" and n == 1) else 0
            k0 = (3 + extra) & M64
            lines.extend(
                [
                    "let lift_0 (seed : int64) : rec_0 =",
                    "  let base0 = { a = seed; b = Int64.logxor seed 0x5555555555555555L } in",
                    f"  Rec_0 ({comb_ref} base0 {i64_lit(k0, mask)})",
                    "",
                ]
            )
        else:
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            ki = (i * 17 + 3 + extra) & M64
            prev_mod = owner[i - 1]
            if prev_mod == mod_idx:
                prev_ctor = f"Rec_{i - 1}"
                prev_ty = f"rec_{i - 1}"
            else:
                prev_ctor = f"Mod_{prev_mod}.Rec_{i - 1}"
                prev_ty = f"Mod_{prev_mod}.rec_{i - 1}"
            lines.extend(
                [
                    f"let lift_{i} ({prev_ctor} inner : {prev_ty}) : rec_{i} =",
                    f"  Rec_{i} ({comb_ref} inner {i64_lit(ki, mask)})",
                    "",
                ]
            )

    if edit == "bad" and mod_idx == m - 1:
        rec0_ty = "rec_0" if mod_idx == 0 else "Mod_0.rec_0"
        lines.extend(
            [
                f"type bad_nominal = Bad_nominal of {nb_type}",
                f"let bad_nominal_mismatch (x : bad_nominal) : {rec0_ty} = x",
                "",
            ]
        )

    if not lines:
        lines.append("let () = ()\n")
        return "".join(lines)
    return "\n".join(lines) + "\n"


def render_main(owner: list[int], n: int) -> str:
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
        "let step_acc (acc : int64) (node : Mod_0.node_base) (idx : int64) : int64 =",
        "  let term = Int64.logxor node.Mod_0.a (Int64.add (Int64.shift_left node.Mod_0.b 1) idx) in",
        "  let rot = Int64.logor (Int64.shift_left acc 3) (Int64.shift_right_logical acc 61) in",
        "  Int64.logxor rot term",
        "",
    ]

    chunks: list[tuple[int, int, int]] = []
    for c_start in range(0, n, CHUNK_SIZE):
        c_end = min(n, c_start + CHUNK_SIZE)
        cid = len(chunks)
        chunks.append((cid, c_start, c_end))
        if c_start == 0:
            lines.append(f"let run_chunk_{cid} (seed : int64) =")
            lines.append("  let r_0 = Mod_0.lift_0 seed in")
            lines.append("  let Mod_0.Rec_0 n_0 = r_0 in")
            lines.append("  let acc = ref (step_acc 0L n_0 0L) in")
            start_i = 1
        else:
            prev_i = c_start - 1
            prev_m = owner[prev_i]
            lines.append(
                f"let run_chunk_{cid} (init_acc : int64) (r_{prev_i} : Mod_{prev_m}.rec_{prev_i}) ="
            )
            lines.append("  let acc = ref init_acc in")
            start_i = c_start

        for i in range(start_i, c_end):
            m_idx = owner[i]
            lines.append(f"  let r_{i} = Mod_{m_idx}.lift_{i} r_{i - 1} in")
            lines.append(f"  let Mod_{m_idx}.Rec_{i} n_{i} = r_{i} in")
            lines.append(f"  acc := step_acc !acc n_{i} 0x{i:x}L;")

        last_i = c_end - 1
        lines.append(f"  (!acc, r_{last_i})")
        lines.append("")

    lines.extend(
        [
            "let () =",
            "  let seed = if Array.length Sys.argv > 1 then parse_u64 Sys.argv.(1) else 1L in",
            "  let (acc, r_0) = run_chunk_0 seed in",
        ]
    )
    prev_var = "r_0"
    for cid, c_start, c_end in chunks[1:]:
        next_var = f"r_{cid}"
        lines.append(f"  let (acc, {next_var}) = run_chunk_{cid} acc {prev_var} in")
        prev_var = next_var
    lines.append(f"  ignore {prev_var};")
    lines.append('  Printf.printf "%016Lx\\n" acc')
    return "\n".join(lines) + "\n"


def main() -> int:
    ap = argparse.ArgumentParser(description="OCaml scale_types stress emitter")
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
    owner: list[int] = [0] * n
    for mod_idx, (start, end) in enumerate(ranges):
        for i in range(start, end):
            owner[i] = mod_idx

    sources: list[Path] = []
    total_loc = 0

    for mod_idx, (start, end) in enumerate(ranges):
        src = render_module(mod_idx, start, end, owner, n, m, args.edit, seed)
        mod_path = out_dir / f"mod_{mod_idx}.ml"
        write_if_changed(mod_path, src)
        sources.append(mod_path)
        total_loc += src.count("\n")

    main_src = render_main(owner, n)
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
