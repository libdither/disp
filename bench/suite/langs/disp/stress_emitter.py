#!/usr/bin/env python3
"""Parametric compile-stress emitter for Disp (`scale_funcs`)."""

from __future__ import annotations

import argparse
import json
from pathlib import Path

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


def emit_fn(i: int, edit: str, num_funcs: int, mix_ref: str, hex_ref: str) -> list[str]:
    extra = 1 if (edit == "leaf" and i == num_funcs - 1) else 0
    k0 = (i * 17 + 3 + extra) & U64_MASK
    k1 = (i * 31 + 7) & U64_MASK
    k2 = (i * 13 + 5) & U64_MASK
    k3 = (i * 29 + 11) & U64_MASK
    return [
        f'raw let k0_{i} := {hex_ref}("{k0:x}")',
        f'raw let k1_{i} := {hex_ref}("{k1:x}")',
        f'raw let k2_{i} := {hex_ref}("{k2:x}")',
        f'raw let k3_{i} := {hex_ref}("{k3:x}")',
        f"raw fn_{i} := {{x}} => {{",
        f"\tlet v0 := {mix_ref}(x, k0_{i})",
        f"\tlet v1 := U64.add(U64.bit_xor(v0, U64.shr_u(v0, U_11)), k1_{i})",
        "\tlet v2 :=",
        "\t\tif (U64.is_zero(U64.bit_and(v1, U_1))) {",
        f"\t\t\tU64.bit_xor(U64.add(v1, k2_{i}), U64.shl(v1, U_5))",
        "\t\t} else {",
        f"\t\t\tU64.add(U64.bit_xor(v1, k3_{i}), U64.shr_u(v1, U_3))",
        "\t\t}",
        "\tU64.bit_xor(v2, U64.shr_u(v2, U_19))",
        "}",
    ]


def emit_mod0(func_ids: list[int], num_funcs: int, edit: str) -> str:
    mix_c = "bf58476d1ce4e5b9" if edit == "shared" else "9e3779b97f4a7c15"
    lines = [
        f'raw open use raw "{LIB_PRELUDE}"',
        f'raw open use raw "{LIB_LIST}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_U64}"',
        "",
        "raw let U_1 := U64.one",
        "raw let U_3 := U64.of_nat(3)",
        "raw let U_4 := U64.of_nat(4)",
        "raw let U_5 := U64.of_nat(5)",
        "raw let U_7 := U64.of_nat(7)",
        "raw let U_11 := U64.of_nat(11)",
        "raw let U_13 := U64.of_nat(13)",
        "raw let U_17 := U64.of_nat(17)",
        "raw let U_19 := U64.of_nat(19)",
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
        f'raw let U_MIX_C := u64_hex("{mix_c}")',
        "",
        "raw shared_mix := {x, k} => {",
        "\tlet a := U64.add(U64.add(U64.bit_xor(x, U64.shr_u(x, U_13)), k), U_MIX_C)",
        "\tlet k3 := U64.add(U64.mul(k, U_3), U_1)",
        "\tlet b := U64.add(U64.bit_xor(a, U64.shl(a, U_7)), k3)",
        "\tU64.bit_xor(b, U64.shr_u(b, U_17))",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, "shared_mix", "u64_hex"))
        lines.append("")
    if edit == "bad" and num_funcs > 0 and func_ids and func_ids[-1] == num_funcs - 1:
        lines.append("raw bad_edit_trigger := undefined_scale_funcs_symbol(U_1)")
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(mod_idx: int, num_modules: int, func_ids: list[int], num_funcs: int, edit: str) -> str:
    lines = [
        f'raw open use raw "{LIB_PRELUDE}"',
        f'raw open use raw "{LIB_LIST}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_U64}"',
        'raw let m0 := use raw "mod_0.disp"',
        "",
        "raw let U_1 := U64.one",
        "raw let U_3 := U64.of_nat(3)",
        "raw let U_5 := U64.of_nat(5)",
        "raw let U_11 := U64.of_nat(11)",
        "raw let U_19 := U64.of_nat(19)",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_fn(i, edit, num_funcs, "m0.shared_mix", "m0.u64_hex"))
        lines.append("")
    if not func_ids:
        lines.append(f"raw mod_{mod_idx}_marker := U_1")
        lines.append("")
    if edit == "bad" and mod_idx == num_modules - 1:
        lines.append("raw bad_edit_trigger := undefined_scale_funcs_symbol(U_1)")
        lines.append("")
    return "\n".join(lines)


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

    # Chunk accumulator updates so no single function has deeply nested lets.
    chunks: list[tuple[int, int]] = []
    for start in range(0, num_funcs, CHUNK_SIZE):
        end = min(start + CHUNK_SIZE, num_funcs)
        c_idx = len(chunks)
        chunks.append((start, end))
        lines.append(f"raw let chunk_{c_idx} := {{acc0}} => {{")
        prev = "acc0"
        for i in range(start, end):
            nxt = f"a{i - start + 1}"
            m_idx = func_to_mod[i]
            lines.append(
                f"\tlet {nxt} := U64.bit_xor(m_{m_idx}.fn_{i}({prev}), U64.add(U64.shl({prev}, U_ONE), idx_{i}))"
            )
            prev = nxt
        lines.append(f"\t{prev}")
        lines.append("}")
        lines.append("")

    lines.append("raw let run_all := {seed} => {")
    prev = "seed"
    for c_idx in range(len(chunks)):
        nxt = f"c{c_idx + 1}"
        lines.append(f"\tlet {nxt} := chunk_{c_idx}({prev})")
        prev = nxt
    lines.append(f"\t{prev}")
    lines.append("}")
    lines.append("")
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
    parser = argparse.ArgumentParser(description="Emit Disp scale_funcs compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated functions N")
    parser.add_argument("--modules", type=int, required=True, help="Number of modules M")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory")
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
            content = emit_mod0(buckets[0], num_funcs, args.edit)
            if args.edit == "bad" and num_modules == 1 and "bad_edit_trigger" not in content:
                content += "raw bad_edit_trigger := undefined_scale_funcs_symbol(U_1)\n"
        else:
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit)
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
