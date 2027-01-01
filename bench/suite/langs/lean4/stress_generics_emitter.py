#!/usr/bin/env python
"""Parametric `scale_generics` compile-stress emitter for Lean 4."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF
CHUNK_SIZE = 16


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_hex_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:016x}"
    return f"((0x{v ^ mask:016x} : UInt64) ^^^ (0x{mask:016x} : UInt64))"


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

    shared_c = 0x2545F4914F6CDD1D if edit == "shared" else 0x94D049BB133111EB

    sources: list[Path] = []
    total_loc = 0

    for mod_idx, (lo, hi) in enumerate(ranges):
        lines: list[str] = []
        if mod_idx > 0:
            lines.append("import Mod0")
            lines.append("")
        lines.append(f"namespace Mod{mod_idx}")
        lines.append("")
        if mod_idx == 0:
            lines.extend([
                "class Salt (α : Type) where",
                "  salt : UInt64",
                "",
                "@[specialize]",
                "def step (α : Type) [inst : Salt α] (acc : UInt64) : UInt64 :=",
                "  let s : UInt64 := inst.salt",
                f"  let c : UInt64 := 0x{shared_c:016x}",
                "  let a : UInt64 := (acc ^^^ (acc >>> 13)) + s + c",
                "  let b : UInt64 := (a ^^^ (a <<< 7)) * (s ||| 1)",
                "  b ^^^ (b >>> 17)",
                "",
            ])

        salt_cls = "Salt" if mod_idx == 0 else "Mod0.Salt"
        step_ref = "step" if mod_idx == 0 else "Mod0.step"
        for i in range(lo, hi):
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            salt_val = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & M64
            lines.extend([
                f"structure Tag_{i} where",
                f"  unit : Unit := ()",
                "",
                f"instance : {salt_cls} Tag_{i} where",
                f"  salt := {u64_hex_lit(salt_val, mask)}",
                "",
                "@[noinline]",
                f"def apply_{i} (acc : UInt64) : UInt64 :=",
                f"  {step_ref} Tag_{i} acc",
                "",
            ])

        if edit == "bad" and mod_idx == m - 1:
            lines.extend([
                "structure BadTag where",
                "  unit : Unit := ()",
                "",
                f"def bad_generic_error (acc : UInt64) : UInt64 := {step_ref} BadTag acc",
                "",
            ])

        lines.append(f"end Mod{mod_idx}")
        lines.append("")
        text = "\n".join(lines)
        mod_path = out_dir / f"Mod{mod_idx}.lean"
        write_if_changed(mod_path, text)
        sources.append(mod_path)
        total_loc += text.count("\n")

    main_lines: list[str] = [f"import Mod{mod_idx}" for mod_idx in range(m)]
    main_lines.append("")
    main_lines.extend([
        "def toHex16 (v : UInt64) : String := Id.run do",
        '  let digits := "0123456789abcdef".toUTF8',
        "  let mut out := ByteArray.emptyWithCapacity 16",
        "  for i in [0:16] do",
        "    let shift : UInt64 := (60 - i * 4).toUInt64",
        "    let nib := ((v >>> shift) &&& 0xF).toNat",
        "    out := out.push (digits.get! nib)",
        "  return String.fromUTF8! out",
        "",
    ])

    chunk_names: list[str] = []
    for start in range(0, n, CHUNK_SIZE):
        end = min(n, start + CHUNK_SIZE)
        cname = f"chunk_{len(chunk_names)}"
        chunk_names.append(cname)
        main_lines.append(f"def {cname} (acc0 : UInt64) : UInt64 :=")
        prev = "acc0"
        for i in range(start, end):
            mod_idx = owner_mod[i]
            nxt = f"a{i}"
            main_lines.append(f"  let {nxt} : UInt64 := Mod{mod_idx}.apply_{i} {prev} ^^^ (({prev} <<< 1) + {i})")
            prev = nxt
        main_lines.append(f"  {prev}")
        main_lines.append("")

    level = chunk_names
    lvl_idx = 0
    while len(level) > CHUNK_SIZE:
        next_level: list[str] = []
        for start in range(0, len(level), CHUNK_SIZE):
            group = level[start : start + CHUNK_SIZE]
            sname = f"super_{lvl_idx}_{len(next_level)}"
            next_level.append(sname)
            main_lines.append(f"def {sname} (acc0 : UInt64) : UInt64 :=")
            prev = "acc0"
            for idx_g, fn_name in enumerate(group):
                nxt = f"s{idx_g}"
                main_lines.append(f"  let {nxt} : UInt64 := {fn_name} {prev}")
                prev = nxt
            main_lines.append(f"  {prev}")
            main_lines.append("")
        level = next_level
        lvl_idx += 1

    main_lines.append("def runAll (seed : UInt64) : UInt64 :=")
    prev = "seed"
    for idx_g, fn_name in enumerate(level):
        nxt = f"r{idx_g}"
        main_lines.append(f"  let {nxt} : UInt64 := {fn_name} {prev}")
        prev = nxt
    main_lines.append(f"  {prev}")
    main_lines.append("")

    main_lines.extend([
        "def main (args : List String) : IO Unit := do",
        "  let seed : UInt64 := match args.head? >>= String.toNat? with",
        "    | some v => v.toUInt64",
        "    | none => 1",
        "  IO.println (toHex16 (runAll seed))",
        "",
    ])

    main_text = "\n".join(main_lines)
    main_path = out_dir / "Main.lean"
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
    ap = argparse.ArgumentParser(description="Lean 4 scale_generics emitter")
    ap.add_argument("--funcs", type=int, required=True)
    ap.add_argument("--modules", type=int, default=1)
    ap.add_argument("--out-dir", type=Path, required=True)
    ap.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    ap.add_argument("--seed", type=int, default=None)
    args = ap.parse_args()
    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    manifest = emit(args.funcs, args.modules, args.out_dir, args.edit, seed)
    print(json.dumps(manifest))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
