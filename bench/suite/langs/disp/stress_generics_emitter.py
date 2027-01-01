#!/usr/bin/env python3
"""Parametric compile-stress emitter for Disp (`scale_generics`)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

from stress_funcs_emitter import literal

REPO_ROOT = Path(__file__).resolve().parents[4]
LIB_PRELUDE = str(REPO_ROOT / "lib/prelude.disp")
LIB_LIST = str(REPO_ROOT / "lib/list.disp")
LIB_RAW_UTIL = str(REPO_ROOT / "lib/raw_util.disp")
LIB_IO = str(REPO_ROOT / "lib/io.disp")
LIB_U64 = str(REPO_ROOT / "lib/wasm/u64.disp")

U64_MASK = (1 << 64) - 1
CHUNK_SIZE = 16


def write_if_changed(path: Path, content: str) -> None:
    if path.exists():
        try:
            if path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    path.write_text(content, encoding="utf-8")


def partition_funcs(num_funcs: int, num_modules: int) -> list[list[int]]:
    buckets: list[list[int]] = [[] for _ in range(num_modules)]
    if num_funcs <= 0:
        return buckets
    for i in range(num_funcs):
        if num_funcs >= num_modules:
            m = (i * num_modules) // num_funcs
        elif i == num_funcs - 1:
            m = num_modules - 1
        else:
            m = i
        buckets[m].append(i)
    return buckets


def emit_tag_and_step(i: int, edit: str, num_funcs: int, mk_ref: str, hex_ref: str, seed: int) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    salt = (i * 0x9E3779B97F4A7C15 + 0xBF58476D1CE4E5B9 + extra) & U64_MASK
    return [
        f'raw Tag_{i} := {{ tag_id := {hex_ref}("{i:x}"), salt := {literal(salt, seed, hex_ref)} }}',
        f"raw step_{i} := {mk_ref}(Tag_{i})",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int) -> str:
    step_c = "2545f4914f6cdd1d" if edit == "shared" else "94d049bb133111eb"
    lines = [
        f'raw open use raw "{LIB_PRELUDE}"',
        f'raw open use raw "{LIB_LIST}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_U64}"',
        "",
        "raw make_record := {names, vals} => pair(names, vals)",
        "raw list_const := {x} => x",
        "raw rec lookup_field := {r, name} =>",
        "\tif (not(is_fork(r) && is_fork(r.fst) && is_fork(r.snd))) { t }",
        "\telse {",
        "\t\tlet (names, vals) := r",
        "\t\tif (names.fst == name) { t(vals.fst) }",
        "\t\telse { lookup_field((names.snd, vals.snd), name) }",
        "\t}",
        "raw field_or := {r, name, dflt} =>",
        "\tif let Stem(v) = lookup_field(r, name) { v } else { dflt }",
        "raw field := {r, name} => field_or(r, name, t)",
        "",
        "raw let U_1 := U64.one",
        "raw let U_4 := U64.of_nat(4)",
        "raw let U_7 := U64.of_nat(7)",
        "raw let U_13 := U64.of_nat(13)",
        "raw let U_17 := U64.of_nat(17)",
        "",
        "raw let rec u64_hex_go := {xs, acc} =>",
        "\tif (xs.is_nil) { acc }",
        "\telse {",
        "\t\tlet c := xs.head",
        "\t\tlet nib := if (nat_le(97, c)) { raw_nat_sub(c, 87) } else { raw_nat_sub(c, 48) }",
        "\t\tu64_hex_go(xs.tail, U64.bit_or(U64.shl(acc, U_4), U64.of_nat(nib)))",
        "\t}",
        "",
        "raw u64_hex := {s} => u64_hex_go(s, U64.zero)",
        "",
        f'raw let U_STEP_C := u64_hex("{step_c}")',
        "",
        "raw mk_step := {tag} => {",
        "\tlet s := tag.salt",
        "\tlet s_odd := U64.bit_or(s, U_1)",
        "\t{acc} => {",
        "\t\tlet a := U64.add(U64.add(U64.bit_xor(acc, U64.shr_u(acc, U_13)), s), U_STEP_C)",
        "\t\tlet b := U64.mul(U64.bit_xor(a, U64.shl(a, U_7)), s_odd)",
        "\t\tU64.bit_xor(b, U64.shr_u(b, U_17))",
        "\t}",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_tag_and_step(i, edit, num_funcs, "mk_step", "u64_hex", seed))
        lines.append("")
    if edit == "bad" and num_modules == 1:
        lines.append("raw bad_edit_trigger := mk_step(UndefinedTag_bad)")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str, seed: int) -> str:
    lines = [
        f'raw open use raw "{LIB_PRELUDE}"',
        f'raw open use raw "{LIB_LIST}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_U64}"',
        'raw let m0 := use raw "mod_0.disp"',
        "raw let make_record := m0.make_record",
        "raw let list_const := m0.list_const",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_tag_and_step(i, edit, num_funcs, "m0.mk_step", "m0.u64_hex", seed))
        lines.append("")
    if not func_ids:
        lines.append(f"raw mod_{mod_idx}_marker := U64.one")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("raw bad_edit_trigger := m0.mk_step(UndefinedTag_bad)")
        lines.append("")
    return "\n".join(lines)


def emit_chunk_layers(lines: list[str], names: list[str]) -> str:
    """Group sequential accumulator functions into bounded-depth layers."""
    layer = 0
    cur = names
    while len(cur) > CHUNK_SIZE:
        nxt_layer: list[str] = []
        for g_idx, start in enumerate(range(0, len(cur), CHUNK_SIZE)):
            group = cur[start : start + CHUNK_SIZE]
            fn_name = f"layer_{layer}_{g_idx}"
            lines.append(f"raw let {fn_name} := {{acc0}} => {{")
            prev = "acc0"
            for j, callee in enumerate(group):
                nxt = f"v{j + 1}"
                lines.append(f"\tlet {nxt} := {callee}({prev})")
                prev = nxt
            lines.append(f"\t{prev}")
            lines.append("}")
            lines.append("")
            nxt_layer.append(fn_name)
        cur = nxt_layer
        layer += 1
    lines.append("raw let run_all := {seed} => {")
    prev = "seed"
    for j, callee in enumerate(cur):
        nxt = f"c{j + 1}"
        lines.append(f"\tlet {nxt} := {callee}({prev})")
        prev = nxt
    lines.append(f"\t{prev}")
    lines.append("}")
    lines.append("")
    return "run_all"


def emit_main(buckets: list[list[int]], num_funcs: int, num_modules: int) -> str:
    func_to_mod: dict[int, int] = {}
    for m_idx, fids in enumerate(buckets):
        for fid in fids:
            func_to_mod[fid] = m_idx

    lines = [
        f'raw open use raw "{LIB_PRELUDE}"',
        f'raw open use raw "{LIB_LIST}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_IO}"',
        f'raw open use raw "{LIB_U64}"',
        "raw let eff_bind := IO.bind",
    ]
    for m_idx in range(num_modules):
        lines.append(f'raw let m_{m_idx} := use raw "mod_{m_idx}.disp"')
    lines.extend([
        "",
        "raw let U_ZERO := U64.zero",
        "raw let U_ONE := U64.one",
        "raw let U_4 := U64.of_nat(4)",
        "raw let U_10 := U64.of_nat(10)",
        "raw let U_15 := U64.of_nat(15)",
        "",
        "raw let rec parse_u64 := {xs, acc} =>",
        "\tif (xs.is_nil) { acc }",
        "\telse { parse_u64(xs.tail, U64.add(U64.mul(acc, U_10), U64.of_nat(raw_nat_sub(xs.head, 48)))) }",
        "",
        "raw let rec hex16_go := {k, v, acc} =>",
        "\tif (is_zero(k)) { acc }",
        "\telse {",
        "\t\tlet nib := U64.to_nat(U64.bit_and(v, U_15))",
        "\t\tlet ch := if (nat_lt(nib, 10)) { raw_nat_add(48, nib) } else { raw_nat_add(87, nib) }",
        "\t\thex16_go(nat_pred(k), U64.shr_u(v, U_4), [ch, ...acc])",
        "\t}",
        "",
    ])

    for i in range(num_funcs):
        lines.append(f'raw let idx_{i} := m_0.u64_hex("{i:x}")')
    lines.append("")

    chunk_names: list[str] = []
    for start in range(0, num_funcs, CHUNK_SIZE):
        end = min(start + CHUNK_SIZE, num_funcs)
        c_idx = len(chunk_names)
        cname = f"chunk_{c_idx}"
        chunk_names.append(cname)
        lines.append(f"raw let {cname} := {{acc0}} => {{")
        prev = "acc0"
        for i in range(start, end):
            nxt = f"a{i - start + 1}"
            m_idx = func_to_mod[i]
            lines.append(
                f"\tlet {nxt} := U64.bit_xor(m_{m_idx}.step_{i}({prev}), U64.add(U64.shl({prev}, U_ONE), idx_{i}))"
            )
            prev = nxt
        lines.append(f"\t{prev}")
        lines.append("}")
        lines.append("")

    emit_chunk_layers(lines, chunk_names)
    lines.append('raw solve := {arg} => raw_str_concat([hex16_go(16, run_all(parse_u64(arg, U_ZERO)), []), [10]])')
    lines.append("")
    lines.append("raw main := {")
    lines.append("\targs <- IO.args")
    lines.append('\tlet arg := if (args.is_nil) { "1" } else { args.head }')
    lines.append("\tIO.write_bytes(solve(arg))")
    lines.append("}")
    lines.append("")
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description="Emit Disp scale_generics compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated tag types N")
    parser.add_argument("--modules", type=int, required=True, help="Number of modules M")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory")
    parser.add_argument("--seed", type=int, default=os.getenv("DISP_STRESS_SEED", "0"))
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    args = parser.parse_args()

    num_funcs = max(1, args.funcs)
    num_modules = max(1, args.modules)
    out_dir = args.out_dir.resolve()
    out_dir.mkdir(parents=True, exist_ok=True)

    buckets = partition_funcs(num_funcs, num_modules)
    sources: list[Path] = []
    total_loc = 0

    for m_idx in range(num_modules):
        path = out_dir / f"mod_{m_idx}.disp"
        if m_idx == 0:
            content = emit_mod0(buckets[0], num_funcs, num_modules, args.edit, args.seed)
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, args.seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.disp"
    main_content = emit_main(buckets, num_funcs, num_modules)
    write_if_changed(entry, main_content)
    sources.append(entry)
    total_loc += sum(1 for ln in main_content.splitlines() if ln.strip())

    manifest = {
        "entry": str(entry),
        "sources": [str(p) for p in sources],
        "funcs": num_funcs,
        "modules": num_modules,
        "loc": total_loc,
    }
    print(json.dumps(manifest))


if __name__ == "__main__":
    main()
