#!/usr/bin/env python
"""Parametric `scale_types` compile-stress emitter for Omega v0.1.0 (with sMLTT proof leaves)."""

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


def qual(target_mod: int, cur_mod: int, name: str) -> str:
    return name if target_mod == cur_mod else f"|mod{target_mod}|::{name}"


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
        lines: list[str] = ["use {omega}/language/core/proof/foundation.omg as proof;"]
        imports: list[int] = []
        if mod_idx > 0:
            imports.append(0)
        if lo < hi and lo > 0:
            prev_m = owner_mod[lo - 1]
            if prev_m != mod_idx and prev_m not in imports:
                imports.append(prev_m)
        for imp in imports:
            lines.append(f"use mod{imp}.omg;")
        lines.append("")

        if mod_idx == 0:
            lines.extend([
                "public data NodeBase [copy] {",
                "    a: u64;",
                "    b: u64;",
                "}",
                "",
                "public machine combine(",
                "    x: NodeBase,",
                "    k: u64",
                ") -> NodeBase",
                "    reaches none {",
                f"    let c: u64 = {u64_lit(shared_c, seed_delta(seed, 0, 0x3333))};",
                "    let na: u64 = (x.a ^ (x.b >>% 11u64)) +% k +% c;",
                "    let nb: u64 = (x.b ^ (na <<% 5u64)) +% (k *% 3u64 +% 1u64);",
                "    NodeBase { a: na ^ (na >>% 17u64), b: nb ^ (nb >>% 19u64) }",
                "}",
                "",
            ])

        nb_ty = qual(0, mod_idx, "NodeBase")
        comb_fn = qual(0, mod_idx, "combine")

        for i in range(lo, hi):
            extra = 1 if (edit == "leaf" and i == n - 1) else 0
            k_val = (i * 17 + 3 + extra) & M64
            k_expr = u64_lit(k_val, seed_delta(seed, i, 9))
            lines.extend([
                f"public data Rec_{i} [copy] {{",
                f"    inner: {nb_ty};",
                "}",
                "",
            ])
            if i == 0:
                lines.extend([
                    "public machine lift_0(",
                    "    seed: u64",
                    ") -> Rec_0",
                    "    reaches none {",
                    f"    let base0: {nb_ty} = {nb_ty} {{ a: seed, b: seed ^ 0x5555555555555555u64 }};",
                    f"    Rec_0 {{ inner: {comb_fn}(base0, {k_expr}) }}",
                    "}",
                    "",
                ])
            else:
                prev_ty = qual(owner_mod[i - 1], mod_idx, f"Rec_{i - 1}")
                lines.extend([
                    f"public machine lift_{i}(",
                    f"    prev: {prev_ty}",
                    f") -> Rec_{i}",
                    "    reaches none {",
                    f"    Rec_{i} {{ inner: {comb_fn}(prev.inner, {k_expr}) }}",
                    "}",
                    "",
                ])
            lines.extend([
                f"public machine tag_{i}() -> u64",
                "    reaches none",
                f"    ensures result == 0x{k_val:016x}u64 && result > 0u64 {{",
                f"    0x{k_val:016x}u64",
                "}",
                "",
                f"public machine leaf_proof_{i}(",
                f"    nb: {nb_ty}",
                f") -> {nb_ty}",
                "    reaches none",
                f"    ensures |proof|::Identity::<{nb_ty}>(result, nb) {{",
                f"    let r: Rec_{i} = Rec_{i} {{ inner: nb }};",
                "    r.inner",
                "}",
                "",
            ])

        if edit == "bad" and mod_idx == m - 1:
            lines.extend([
                "public machine bad_leaf_check()",
                "    reaches none",
                "    ensures |proof|::Identity::<u64>(0u64, 1u64) {",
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
        "machine step_acc(",
        "    acc: u64,",
        "    nb: |mod0|::NodeBase,",
        "    i: u64",
        ") -> u64",
        "    reaches none {",
        "    let term: u64 = nb.a ^ ((nb.b <<% 1u64) +% i);",
        "    let rot: u64 = (acc <<% 3u64) | (acc >>% 61u64);",
        "    rot ^ term",
        "}",
        "",
        "data ChainState<R [copy]> [copy] {",
        "    rec: R;",
        "    acc: u64;",
        "}",
        "",
    ])

    chunk_metas: list[tuple[str, int, int]] = []
    for start in range(0, n, CHUNK_SIZE):
        end = min(n, start + CHUNK_SIZE)
        cname = f"chunk_{len(chunk_metas)}"
        chunk_metas.append((cname, start, end))
        end_ty = f"|mod{owner_mod[end - 1]}|::Rec_{end - 1}"
        if start == 0:
            main_lines.append(f"machine {cname}(seed: u64) -> ChainState<{end_ty}> reaches none {{")
            main_lines.append(f"    let r_0: |mod{owner_mod[0]}|::Rec_0 = |mod{owner_mod[0]}|::lift_0(seed);")
            main_lines.append("    let acc_0: u64 = step_acc(0u64, r_0.inner, 0u64);")
            for i in range(1, end):
                mi = owner_mod[i]
                main_lines.append(f"    let r_{i}: |mod{mi}|::Rec_{i} = |mod{mi}|::lift_{i}(r_{i - 1});")
                main_lines.append(f"    let acc_{i}: u64 = step_acc(acc_{i - 1}, r_{i}.inner, {i}u64);")
            main_lines.append(f"    ChainState::<{end_ty}> {{ rec: r_{end - 1}, acc: acc_{end - 1} }}")
            main_lines.append("}")
            main_lines.append("")
        else:
            prev_ty = f"|mod{owner_mod[start - 1]}|::Rec_{start - 1}"
            main_lines.append(
                f"machine {cname}(prev: ChainState<{prev_ty}>) -> ChainState<{end_ty}> reaches none {{"
            )
            for i in range(start, end):
                mi = owner_mod[i]
                r_in = "prev.rec" if i == start else f"r_{i - 1}"
                a_in = "prev.acc" if i == start else f"acc_{i - 1}"
                main_lines.append(f"    let r_{i}: |mod{mi}|::Rec_{i} = |mod{mi}|::lift_{i}({r_in});")
                main_lines.append(f"    let acc_{i}: u64 = step_acc({a_in}, r_{i}.inner, {i}u64);")
            main_lines.append(f"    ChainState::<{end_ty}> {{ rec: r_{end - 1}, acc: acc_{end - 1} }}")
            main_lines.append("}")
            main_lines.append("")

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
            end_ty = f"|mod{owner_mod[last_end - 1]}|::Rec_{last_end - 1}"
            if first_start == 0:
                main_lines.append(f"machine {sname}(seed: u64) -> ChainState<{end_ty}> reaches none {{")
                st0_ty = f"|mod{owner_mod[group[0][2] - 1]}|::Rec_{group[0][2] - 1}"
                main_lines.append(f"    let st_0: ChainState<{st0_ty}> = {group[0][0]}(seed);")
            else:
                prev_ty = f"|mod{owner_mod[first_start - 1]}|::Rec_{first_start - 1}"
                main_lines.append(
                    f"machine {sname}(prev: ChainState<{prev_ty}>) -> ChainState<{end_ty}> reaches none {{"
                )
                st0_ty = f"|mod{owner_mod[group[0][2] - 1]}|::Rec_{group[0][2] - 1}"
                main_lines.append(f"    let st_0: ChainState<{st0_ty}> = {group[0][0]}(prev);")
            for idx_g in range(1, len(group)):
                gty = f"|mod{owner_mod[group[idx_g][2] - 1]}|::Rec_{group[idx_g][2] - 1}"
                main_lines.append(f"    let st_{idx_g}: ChainState<{gty}> = {group[idx_g][0]}(st_{idx_g - 1});")
            main_lines.append(f"    st_{len(group) - 1}")
            main_lines.append("}")
            main_lines.append("")
        rlevel = next_rlevel
        rlvl += 1

    main_lines.append("machine run_all(seed: u64) -> u64 reaches none {")
    st0_ty = f"|mod{owner_mod[rlevel[0][2] - 1]}|::Rec_{rlevel[0][2] - 1}"
    main_lines.append(f"    let st_0: ChainState<{st0_ty}> = {rlevel[0][0]}(seed);")
    for idx_g in range(1, len(rlevel)):
        gty = f"|mod{owner_mod[rlevel[idx_g][2] - 1]}|::Rec_{rlevel[idx_g][2] - 1}"
        main_lines.append(f"    let st_{idx_g}: ChainState<{gty}> = {rlevel[idx_g][0]}(st_{idx_g - 1});")
    main_lines.append(f"    st_{len(rlevel) - 1}.acc")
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
    ap = argparse.ArgumentParser(description="Omega scale_types emitter")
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
