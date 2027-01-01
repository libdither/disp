#!/usr/bin/env python3
"""Parametric compile-stress emitter for Disp (`scale_types`)."""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path

from stress_funcs_emitter import literal

REPO_ROOT = Path(__file__).resolve().parents[4]
LIB_SURFACE = str(REPO_ROOT / "lib/surface.disp")
LIB_PRELUDE = str(REPO_ROOT / "lib/prelude.disp")
LIB_LIST = str(REPO_ROOT / "lib/list.disp")
LIB_RAW_UTIL = str(REPO_ROOT / "lib/raw_util.disp")
LIB_IO = str(REPO_ROOT / "lib/io.disp")
LIB_U64 = str(REPO_ROOT / "lib/wasm/u64.disp")

U64_MASK = (1 << 64) - 1
CHUNK_SIZE = 8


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


def paired(items: list[str], constructor: str) -> str:
    """Balanced product tree keeping proof join depth logarithmic."""
    if len(items) == 1:
        return items[0]
    mid = len(items) // 2
    return f"{constructor}({paired(items[:mid], constructor)}, {paired(items[mid:], constructor)})"


def emit_rec_lift_and_proof(i: int, edit: str, num_funcs: int, seed: int) -> list[str]:
    is_leaf = i == num_funcs - 1
    extra = 1 if (edit == "leaf" and is_leaf) else 0
    k = (i * 17 + 3 + extra) & U64_MASK

    lines = [
        f'export Enum.new("Rec_{i}", < Mk_{i} : [NodeBase] >)',
        f"unwrap_{i} : {{r : Rec_{i}}} -> NodeBase := {{r}} => if (Rec_{i}.is_mk_{i}(r)) {{ r.snd }} else {{ t }}",
    ]
    if i == 0:
        if edit == "bad" and is_leaf:
            lines.append("lift_chk_0 : {nb : NodeBase} -> Rec_0 := {nb} => nb")
        else:
            lines.append("lift_chk_0 : {nb : NodeBase} -> Rec_0 := {nb} => Rec_0.Mk_0(nb)")
        lines.append("rec_witness_0 : {nb : NodeBase} -> Eq(unwrap_0(lift_chk_0(nb)), nb) := {_nb} => qed")
    else:
        if edit == "bad" and is_leaf:
            if i >= 2:
                lines.append(
                    f"lift_chk_{i} : {{prev : Rec_{i - 1}}} -> Rec_{i} := {{prev}} => Rec_{i}.Mk_{i}(unwrap_0(prev))"
                )
            else:
                lines.append(f"lift_chk_{i} : {{prev : Rec_{i - 1}}} -> Rec_{i} := {{prev}} => prev")
        else:
            lines.append(
                f"lift_chk_{i} : {{prev : Rec_{i - 1}}} -> Rec_{i} := {{prev}} => Rec_{i}.Mk_{i}(unwrap_{i - 1}(prev))"
            )
        lines.append(
            f"rec_witness_{i} : {{prev : Rec_{i - 1}}} -> Eq(unwrap_{i}(lift_chk_{i}(prev)), unwrap_{i - 1}(prev)) := {{_prev}} => qed"
        )
    if is_leaf:
        if edit == "leaf":
            lines.append("leaf_edit_witness : {x : Nat} -> Eq(scale_add(2, succ(x)), succ(succ(succ(x)))) := {_x} => qed")
        else:
            lines.append("leaf_edit_witness : {x : Nat} -> Eq(scale_add(2, x), succ(succ(x))) := {_x} => qed")
    lines.append(f'raw let k_{i} := {literal(k, seed, "u64_hex")}')
    if i == 0:
        lines.extend([
            "raw lift_0 := {seed} => {",
            "\tlet base0 := NodeBase.new(seed, U64.bit_xor(seed, U_SEED_MASK))",
            "\tRec_0.Mk_0(combine(base0, k_0))",
            "}",
        ])
    else:
        lines.append(
            f"raw lift_{i} := {{prev}} => Rec_{i}.Mk_{i}(combine(unwrap_{i - 1}(prev), k_{i}))"
        )
    return lines


def emit_join_proofs(num_funcs: int) -> list[str]:
    lines = ["base_sample : NodeBase := NodeBase.new(t, t)"]
    prev_val = "lift_chk_0(base_sample)"
    lines.append(f"chain_0 : Rec_0 := {prev_val}")
    for i in range(1, num_funcs):
        lines.append(f"chain_{i} : Rec_{i} := lift_chk_{i}(chain_{i - 1})")
    fields = ["Eq(rec_witness_0(base_sample), qed)"] + [
        f"Eq(rec_witness_{i}(chain_{i - 1}), qed)" for i in range(1, num_funcs)
    ]
    proofs = ["qed"] * num_funcs
    lines.append(f"join_proofs : {paired(fields, 'Pair')} := {paired(proofs, '')}")
    return lines


def emit_mod0(func_ids: list[int], num_funcs: int, num_modules: int, edit: str, seed: int) -> str:
    combine_c = "bf58476d1ce4e5b9" if edit == "shared" else "9e3779b97f4a7c15"
    add_step = (
        "scale_add(nat_pred(a), succ(b))"
        if edit == "shared"
        else "succ(scale_add(nat_pred(a), b))"
    )
    lines = [
        f'open use "{LIB_SURFACE}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_U64}"',
        "",
        "rec scale_add : {a : Nat, b : Nat} -> Nat :=>",
        f"\tif (is_zero(a)) {{ b }} else {{ {add_step} }}",
        "",
        'export Record.new("NodeBase", { a : Tree, b : Tree })',
        "",
        "raw let U_1 := U64.one",
        "raw let U_3 := U64.of_nat(3)",
        "raw let U_4 := U64.of_nat(4)",
        "raw let U_5 := U64.of_nat(5)",
        "raw let U_11 := U64.of_nat(11)",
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
        f'raw let U_COMBINE_C := u64_hex("{combine_c}")',
        'raw U_SEED_MASK := u64_hex("5555555555555555")',
        "",
        "raw combine := {x, k} => {",
        "\tlet xa := NodeBase.a(x)",
        "\tlet xb := NodeBase.b(x)",
        "\tlet na := U64.add(U64.add(U64.bit_xor(xa, U64.shr_u(xb, U_11)), k), U_COMBINE_C)",
        "\tlet k3 := U64.add(U64.mul(k, U_3), U_1)",
        "\tlet nb := U64.add(U64.bit_xor(xb, U64.shl(na, U_5)), k3)",
        "\tNodeBase.new(U64.bit_xor(na, U64.shr_u(na, U_17)), U64.bit_xor(nb, U64.shr_u(nb, U_19)))",
        "}",
        "",
    ]
    for i in func_ids:
        lines.extend(emit_rec_lift_and_proof(i, edit, num_funcs, seed))
        lines.append("")
    if num_modules == 1:
        lines.extend(emit_join_proofs(num_funcs))
        lines.append("")
    return "\n".join(lines)


def emit_mod_k(
    mod_idx: int,
    num_modules: int,
    func_ids: list[int],
    num_funcs: int,
    edit: str,
    buckets: list[list[int]],
    seed: int,
) -> str:
    lines = [
        f'open use "{LIB_SURFACE}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_U64}"',
    ]
    if mod_idx == num_modules - 1:
        for prev_m in range(num_modules - 1):
            lines.append(f'open use "mod_{prev_m}.disp"')
    else:
        lines.append('open use "mod_0.disp"')
        if func_ids and func_ids[0] > 0:
            prev_rec = func_ids[0] - 1
            for prev_m in range(1, mod_idx):
                if prev_rec in buckets[prev_m]:
                    lines.append(f'open use "mod_{prev_m}.disp"')
                    break
    lines.append("")

    for i in func_ids:
        lines.extend(emit_rec_lift_and_proof(i, edit, num_funcs, seed))
        lines.append("")
    if not func_ids:
        lines.append(f"mod_{mod_idx}_marker : Eq(scale_add(2, 1), 3) := qed")
        lines.append("")
    if mod_idx == num_modules - 1:
        lines.extend(emit_join_proofs(num_funcs))
        lines.append("")
    return "\n".join(lines)


def emit_chunk_layers(lines: list[str], rest_chunks: list[str]) -> None:
    """Group state-threading chunk functions into bounded-depth layers."""
    layer = 0
    cur = rest_chunks
    while len(cur) > CHUNK_SIZE:
        nxt_layer: list[str] = []
        for g_idx, start in enumerate(range(0, len(cur), CHUNK_SIZE)):
            group = cur[start : start + CHUNK_SIZE]
            fn_name = f"layer_{layer}_{g_idx}"
            lines.append(f"raw let {fn_name} := {{st0}} => {{")
            prev = "st0"
            for j, callee in enumerate(group):
                nxt = f"s{j + 1}"
                lines.append(f"\tlet {nxt} := {callee}({prev})")
                prev = nxt
            lines.append(f"\t{prev}")
            lines.append("}")
            lines.append("")
            nxt_layer.append(fn_name)
        cur = nxt_layer
        layer += 1
    lines.append("raw let run_all := {seed} => {")
    lines.append("\tlet s0 := chunk_0(seed)")
    prev = "s0"
    for j, callee in enumerate(cur):
        nxt = f"s{j + 1}"
        lines.append(f"\tlet {nxt} := {callee}({prev})")
        prev = nxt
    lines.append(f"\t{prev}.snd")
    lines.append("}")
    lines.append("")


def emit_main(num_funcs: int, num_modules: int) -> str:
    lines = [
        f'raw open use raw "{LIB_PRELUDE}"',
        f'raw open use raw "{LIB_LIST}"',
        f'raw open use raw "{LIB_RAW_UTIL}"',
        f'raw open use raw "{LIB_IO}"',
        f'raw open use raw "{LIB_U64}"',
        "raw let eff_bind := IO.bind",
    ]
    for m_idx in range(num_modules):
        lines.append(f'raw open use "mod_{m_idx}.disp"')
    lines.extend([
        "",
        "raw let U_ZERO := U64.zero",
        "raw let U_ONE := U64.one",
        "raw let U_3 := U64.of_nat(3)",
        "raw let U_4 := U64.of_nat(4)",
        "raw let U_10 := U64.of_nat(10)",
        "raw let U_15 := U64.of_nat(15)",
        "raw let U_61 := U64.of_nat(61)",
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
        "raw let mix_node := {acc, inner, idx} => {",
        "\tlet term := U64.bit_xor(NodeBase.a(inner), U64.add(U64.shl(NodeBase.b(inner), U_ONE), idx))",
        "\tlet rot := U64.bit_or(U64.shl(acc, U_3), U64.shr_u(acc, U_61))",
        "\tU64.bit_xor(rot, term)",
        "}",
        "",
    ])

    for i in range(num_funcs):
        lines.append(f'raw let idx_{i} := u64_hex("{i:x}")')
    lines.append("")

    rest_chunks: list[str] = []
    for c_idx, start in enumerate(range(0, num_funcs, CHUNK_SIZE)):
        end = min(start + CHUNK_SIZE, num_funcs)
        if start == 0:
            lines.append("raw let chunk_0 := {seed} => {")
            lines.append("\tlet r0 := lift_0(seed)")
            lines.append("\tlet a0 := mix_node(U_ZERO, unwrap_0(r0), idx_0)")
            prev_r, prev_a = "r0", "a0"
            for i in range(1, end):
                lines.append(f"\tlet r{i} := lift_{i}({prev_r})")
                lines.append(f"\tlet a{i} := mix_node({prev_a}, unwrap_{i}(r{i}), idx_{i})")
                prev_r, prev_a = f"r{i}", f"a{i}"
            lines.append(f"\t({prev_r}, {prev_a})")
            lines.append("}")
            lines.append("")
        else:
            cname = f"chunk_{c_idx}"
            rest_chunks.append(cname)
            lines.append(f"raw let {cname} := {{st}} => {{")
            lines.append("\tlet (r_prev, a_prev) := st")
            prev_r, prev_a = "r_prev", "a_prev"
            for i in range(start, end):
                lines.append(f"\tlet r{i} := lift_{i}({prev_r})")
                lines.append(f"\tlet a{i} := mix_node({prev_a}, unwrap_{i}(r{i}), idx_{i})")
                prev_r, prev_a = f"r{i}", f"a{i}"
            lines.append(f"\t({prev_r}, {prev_a})")
            lines.append("}")
            lines.append("")

    emit_chunk_layers(lines, rest_chunks)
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
    parser = argparse.ArgumentParser(description="Emit Disp scale_types compile-stress benchmark")
    parser.add_argument("--funcs", type=int, required=True, help="Number of generated wrapper types N")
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
            content = emit_mod_k(m_idx, num_modules, buckets[m_idx], num_funcs, args.edit, buckets, args.seed)
        write_if_changed(path, content)
        sources.append(path)
        total_loc += sum(1 for ln in content.splitlines() if ln.strip())

    entry = out_dir / "main.disp"
    main_content = emit_main(num_funcs, num_modules)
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
