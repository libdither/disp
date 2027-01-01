#!/usr/bin/env python
"""Parametric `scale_types` compile-stress emitter for Lean 4 (with proof leaves)."""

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


def u64_lit(val: int, mask: int) -> str:
    v = val & M64
    if not mask:
        return str(v)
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


def qual(target_mod: int, cur_mod: int, name: str) -> str:
    return name if target_mod == cur_mod else f"Mod{target_mod}.{name}"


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
        imports: list[int] = []
        if mod_idx > 0:
            imports.append(0)
        if lo < hi and lo > 0:
            prev_m = owner_mod[lo - 1]
            if prev_m != mod_idx and prev_m not in imports:
                imports.append(prev_m)
        for imp in imports:
            lines.append(f"import Mod{imp}")
        if imports:
            lines.append("")

        lines.append(f"namespace Mod{mod_idx}")
        lines.append("")
        if mod_idx == 0:
            lines.extend([
                "structure NodeBase where",
                "  a : UInt64",
                "  b : UInt64",
                "",
                "@[noinline]",
                "def combine (x : NodeBase) (k : UInt64) : NodeBase :=",
                f"  let c : UInt64 := 0x{shared_c:016x}",
                "  let na : UInt64 := (x.a ^^^ (x.b >>> 11)) + k + c",
                "  let nb : UInt64 := (x.b ^^^ (na <<< 5)) + (k * 3 + 1)",
                "  { a := na ^^^ (na >>> 17), b := nb ^^^ (nb >>> 19) }",
                "",
                "def LeafProp (T : Type) (mk : NodeBase → T) (proj : T → NodeBase) (tagVal : Nat) : Prop :=",
                "  (∀ nb : NodeBase, proj (mk nb) = nb) ∧ tagVal > 0",
                "",
            ])

        nb_ty = qual(0, mod_idx, "NodeBase")
        comb_fn = qual(0, mod_idx, "combine")
        leaf_prop = qual(0, mod_idx, "LeafProp")

        for i in range(lo, hi):
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            mask = seed_mask(seed, i)
            k_val = (i * 17 + 3 + extra) & M64
            lines.extend([
                f"structure Rec_{i} where",
                f"  inner : {nb_ty}",
                "",
            ])
            if i == 0:
                lines.extend([
                    "@[noinline]",
                    "def lift_0 (seed : UInt64) : Rec_0 :=",
                    f"  let base0 : {nb_ty} := {{ a := seed, b := seed ^^^ 0x5555555555555555 }}",
                    f"  {{ inner := {comb_fn} base0 {u64_lit(3 + extra, mask)} }}",
                    "",
                ])
            else:
                prev_ty = qual(owner_mod[i - 1], mod_idx, f"Rec_{i - 1}")
                lines.extend([
                    "@[noinline]",
                    f"def lift_{i} (prev : {prev_ty}) : Rec_{i} :=",
                    f"  {{ inner := {comb_fn} prev.inner {u64_lit(k_val, mask)} }}",
                    "",
                ])
            lines.extend([
                f"def tag_{i} : Nat := {k_val}",
                "",
                f"theorem tag_spec_{i} : tag_{i} = {k_val} := rfl",
                "",
                f"theorem leaf_{i} : {leaf_prop} Rec_{i} Rec_{i}.mk Rec_{i}.inner tag_{i} :=",
                "  ⟨fun _ => rfl, by decide⟩",
                "",
            ])

        if edit == "bad" and mod_idx == m - 1:
            lines.append("theorem bad_leaf_check : (0 : Nat) = 1 := rfl")
            lines.append("")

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
        "@[inline] def stepAcc (acc : UInt64) (nb : Mod0.NodeBase) (i : UInt64) : UInt64 :=",
        "  let term : UInt64 := nb.a ^^^ ((nb.b <<< 1) + i)",
        "  let rot : UInt64 := (acc <<< 3) ||| (acc >>> 61)",
        "  rot ^^^ term",
        "",
    ])

    # Chunked proof-leaf joins so elaboration scales linearly.
    proof_chunks: list[tuple[str, str]] = []
    for start in range(0, n, CHUNK_SIZE):
        end = min(n, start + CHUNK_SIZE)
        cidx = len(proof_chunks)
        prop_name = f"ChunkProp_{cidx}"
        thm_name = f"proof_chunk_{cidx}"
        proof_chunks.append((prop_name, thm_name))

        prop_terms: list[str] = []
        proof_terms: list[str] = []
        for i in range(start, end):
            mi = owner_mod[i]
            prop_terms.append(
                f"Mod0.LeafProp Mod{mi}.Rec_{i} Mod{mi}.Rec_{i}.mk Mod{mi}.Rec_{i}.inner Mod{mi}.tag_{i}"
            )
            proof_terms.append(f"Mod{mi}.leaf_{i}")

        main_lines.append(f"def {prop_name} : Prop :=")
        main_lines.append("  " + " ∧\n  ".join(prop_terms))
        main_lines.append("")
        main_lines.append(f"theorem {thm_name} : {prop_name} :=")
        if len(proof_terms) == 1:
            main_lines.append(f"  {proof_terms[0]}")
        else:
            main_lines.append("  ⟨" + ", ".join(proof_terms) + "⟩")
        main_lines.append("")

    # Tree-reduce proof chunks into a single root theorem `all_leaves_ok`.
    plevel = proof_chunks
    plvl = 0
    while len(plevel) > CHUNK_SIZE:
        next_plevel: list[tuple[str, str]] = []
        for start in range(0, len(plevel), CHUNK_SIZE):
            group = plevel[start : start + CHUNK_SIZE]
            gidx = len(next_plevel)
            pname = f"SuperProp_{plvl}_{gidx}"
            tname = f"super_proof_{plvl}_{gidx}"
            next_plevel.append((pname, tname))
            main_lines.append(f"def {pname} : Prop := " + " ∧ ".join(p for p, _ in group))
            if len(group) == 1:
                main_lines.append(f"theorem {tname} : {pname} := {group[0][1]}")
            else:
                main_lines.append(f"theorem {tname} : {pname} := ⟨" + ", ".join(t for _, t in group) + "⟩")
            main_lines.append("")
        plevel = next_plevel
        plvl += 1

    main_lines.append("def AllLeavesProp : Prop := " + " ∧ ".join(p for p, _ in plevel))
    if len(plevel) == 1:
        main_lines.append(f"theorem all_leaves_ok : AllLeavesProp := {plevel[0][1]}")
    else:
        main_lines.append("theorem all_leaves_ok : AllLeavesProp := ⟨" + ", ".join(t for _, t in plevel) + "⟩")
    main_lines.append("")

    # Chunked runtime chain over nominal wrapper types Rec_0 .. Rec_{N-1}.
    chunk_metas: list[tuple[str, int, int]] = []
    for start in range(0, n, CHUNK_SIZE):
        end = min(n, start + CHUNK_SIZE)
        cname = f"chunk_{len(chunk_metas)}"
        chunk_metas.append((cname, start, end))
        end_ty = f"Mod{owner_mod[end - 1]}.Rec_{end - 1}"
        if start == 0:
            main_lines.append(f"def {cname} (seed : UInt64) : {end_ty} × UInt64 :=")
            main_lines.append(f"  let r_0 := Mod{owner_mod[0]}.lift_0 seed")
            main_lines.append("  let acc_0 := stepAcc 0 r_0.inner 0")
            for i in range(1, end):
                main_lines.append(f"  let r_{i} := Mod{owner_mod[i]}.lift_{i} r_{i - 1}")
                main_lines.append(f"  let acc_{i} := stepAcc acc_{i - 1} r_{i}.inner {i}")
            main_lines.append(f"  (r_{end - 1}, acc_{end - 1})")
            main_lines.append("")
        else:
            prev_ty = f"Mod{owner_mod[start - 1]}.Rec_{start - 1}"
            main_lines.append(f"def {cname} (rPrev : {prev_ty}) (accPrev : UInt64) : {end_ty} × UInt64 :=")
            for i in range(start, end):
                r_in = "rPrev" if i == start else f"r_{i - 1}"
                a_in = "accPrev" if i == start else f"acc_{i - 1}"
                main_lines.append(f"  let r_{i} := Mod{owner_mod[i]}.lift_{i} {r_in}")
                main_lines.append(f"  let acc_{i} := stepAcc {a_in} r_{i}.inner {i}")
            main_lines.append(f"  (r_{end - 1}, acc_{end - 1})")
            main_lines.append("")

    # Tree-reduce runtime chunks if needed.
    rlevel = chunk_metas
    rlvl = 0
    while len(rlevel) > CHUNK_SIZE:
        next_rlevel: list[tuple[str, int, int]] = []
        for gstart in range(0, len(rlevel), CHUNK_SIZE):
            group = rlevel[gstart : gstart + CHUNK_SIZE]
            sname = f"super_{rlvl}_{len(next_rlevel)}"
            first_start = group[0][1]
            last_end = group[-1][2]
            next_rlevel.append((sname, first_start, last_end))
            end_ty = f"Mod{owner_mod[last_end - 1]}.Rec_{last_end - 1}"
            if first_start == 0:
                main_lines.append(f"def {sname} (seed : UInt64) : {end_ty} × UInt64 :=")
                main_lines.append(f"  let (r0, a0) := {group[0][0]} seed")
                for idx_g in range(1, len(group)):
                    main_lines.append(f"  let (r{idx_g}, a{idx_g}) := {group[idx_g][0]} r{idx_g - 1} a{idx_g - 1}")
                main_lines.append(f"  (r{len(group) - 1}, a{len(group) - 1})")
                main_lines.append("")
            else:
                prev_ty = f"Mod{owner_mod[first_start - 1]}.Rec_{first_start - 1}"
                main_lines.append(f"def {sname} (rPrev : {prev_ty}) (accPrev : UInt64) : {end_ty} × UInt64 :=")
                main_lines.append(f"  let (r0, a0) := {group[0][0]} rPrev accPrev")
                for idx_g in range(1, len(group)):
                    main_lines.append(f"  let (r{idx_g}, a{idx_g}) := {group[idx_g][0]} r{idx_g - 1} a{idx_g - 1}")
                main_lines.append(f"  (r{len(group) - 1}, a{len(group) - 1})")
                main_lines.append("")
        rlevel = next_rlevel
        rlvl += 1

    main_lines.append("def runAll (seed : UInt64) : UInt64 :=")
    main_lines.append(f"  let (r0, a0) := {rlevel[0][0]} seed")
    for idx_g in range(1, len(rlevel)):
        main_lines.append(f"  let (r{idx_g}, a{idx_g}) := {rlevel[idx_g][0]} r{idx_g - 1} a{idx_g - 1}")
    main_lines.append(f"  let _ := r{len(rlevel) - 1}")
    main_lines.append(f"  a{len(rlevel) - 1}")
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
    ap = argparse.ArgumentParser(description="Lean 4 scale_types emitter")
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
