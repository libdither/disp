#!/usr/bin/env python
"""Independent Python-side receipt checker for `disp-wire wire-discover --include-certs`.

Performs Python-side AST/certificate replay (`wire_evolve.parse_bit_cert`), linear-weight
proof compilation (`LinearProofBuilder`), independent spec/metadata recomputation, and
32-bit oracle checking on certified specs, mined rules, and discovered superoptimizer
programs. Does not invoke the Disp kernel (`check_cert`).
"""

from __future__ import annotations

import argparse
import ast
import json
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import wire_evolve as we

MASK32 = we.MASK32
TRACK_B_MULTIPLIERS = {3, 5, 6, 7, 9, 10, 11, 15, 18, 21, 27, 30, 31, 33}

HYBRID_DEFS: dict[str, tuple[str, str, int, int, int]] = {
    "mul_13x_add_clear_lsb": ("hybrid_add", "BAdd", 13, 1, 1),
    "mul_14x_add_isolate_lsb": ("hybrid_add", "BAdd", 14, 2, 1),
    "mul_23x_add_clear_lsb": ("hybrid_add", "BAdd", 23, 1, 1),
    "mul_29x_add_clear_two_lsbs": ("hybrid_add", "BAdd", 29, 3, 1),
    "mul_31x_add_clear_lsb": ("hybrid_add", "BAdd", 31, 1, 1),
    "mul_31x_add_isolate_lsb": ("hybrid_add", "BAdd", 31, 2, 1),
    "mul_45x_add_clear_lsb": ("hybrid_add", "BAdd", 45, 1, 1),
    "mul_63x_add_clear_lsb": ("hybrid_add", "BAdd", 63, 1, 1),
    "mul_63x_add_isolate_lsb": ("hybrid_add", "BAdd", 63, 2, 1),
    "mul_63x_add_clear_two_lsbs": ("hybrid_add", "BAdd", 63, 3, 1),
    "mul_127x_add_clear_lsb": ("hybrid_add", "BAdd", 127, 1, 1),
    "mul_15x_sub_clear_lsb": ("hybrid_sub", "BSub", 15, 1, 1),
    "mul_31x_sub_isolate_lsb": ("hybrid_sub", "BSub", 31, 2, 1),
    "mul_63x_sub_clear_two_lsbs": ("hybrid_sub", "BSub", 63, 3, 1),
    "mul_127x_sub_isolate_lsb": ("hybrid_sub", "BSub", 127, 2, 1),
    "mul_15x_xor_clear_lsb": ("hybrid_xor", "BXor", 15, 1, 1),
    "mul_29x_xor_clear_lsb": ("hybrid_xor", "BXor", 29, 1, 1),
    "mul_31x_xor_isolate_lsb": ("hybrid_xor", "BXor", 31, 2, 1),
    "mul_63x_xor_clear_two_lsbs": ("hybrid_xor", "BXor", 63, 3, 1),
    "mul_15x_and_clear_lsb": ("hybrid_and", "BAnd", 15, 1, 1),
    "mul_31x_and_clear_lsb": ("hybrid_and", "BAnd", 31, 1, 1),
    "mul_63x_and_clear_two_lsbs": ("hybrid_and", "BAnd", 63, 3, 1),
    "mul_15x_add_3_clear_lsb": ("hybrid_scaled", "BAdd", 15, 1, 3),
    "mul_31x_xor_5_isolate_lsb": ("hybrid_scaled", "BXor", 31, 2, 5),
}

EXTENDED_UNARY_ORACLES = {
    "gray_code": lambda a: (a[0] ^ (a[0] >> 1)) & MASK32,
    "right_propagate_lsb": lambda a: (a[0] | ((a[0] - 1) & MASK32)) & MASK32,
    "isolate_rightmost_zero": lambda a: ((~a[0]) & ((a[0] + 1) & MASK32)) & MASK32,
    "trailing_zeros_mask": lambda a: ((~a[0]) & ((a[0] - 1) & MASK32)) & MASK32,
    "smear_trailing_ones": lambda a: (a[0] ^ ((a[0] + 1) & MASK32)) & MASK32,
    "turn_off_rightmost_ones": lambda a: ((((a[0] | ((a[0] - 1) & MASK32)) + 1) & MASK32) & a[0]) & MASK32,
    "clear_lsb": lambda a: (a[0] & ((a[0] - 1) & MASK32)) & MASK32,
    "isolate_lsb": lambda a: (a[0] & ((-a[0]) & MASK32)) & MASK32,
    "set_lowest_zero": lambda a: (a[0] | ((a[0] + 1) & MASK32)) & MASK32,
    "trailing_ones_mask": lambda a: (a[0] ^ ((a[0] - 1) & MASK32)) & MASK32,
    "mul_6x": lambda a: (a[0] * 6) & MASK32,
    "mul_7x": lambda a: (a[0] * 7) & MASK32,
    "mul_9x": lambda a: (a[0] * 9) & MASK32,
    "mul_10x": lambda a: (a[0] * 10) & MASK32,
    "mul_12x": lambda a: (a[0] * 12) & MASK32,
    "mul_14x": lambda a: (a[0] * 14) & MASK32,
    "mul_15x": lambda a: (a[0] * 15) & MASK32,
    "mul_31x": lambda a: (a[0] * 31) & MASK32,
    "clear_two_lsbs": lambda a: (
        ((a[0] & ((a[0] - 1) & MASK32)) & (((a[0] & ((a[0] - 1) & MASK32)) - 1) & MASK32)) & MASK32
    ),
    "x_plus_two_not_x": lambda a: (a[0] + (((~a[0]) & MASK32) << 1)) & MASK32,
}

EXTENDED_BINARY_ORACLES = {
    "bitwise_nand": lambda a: (~(a[0] & a[1])) & MASK32,
    "bitwise_nor": lambda a: (~(a[0] | a[1])) & MASK32,
    "bitwise_xnor": lambda a: (~(a[0] ^ a[1])) & MASK32,
    "and_not": lambda a: (a[0] & (~a[1])) & MASK32,
    "or_not": lambda a: (a[0] | ((~a[1]) & MASK32)) & MASK32,
    "logical_half_diff": lambda a: ((a[0] - a[1]) & MASK32) >> 1,
    "add_plus_one": lambda a: (a[0] + a[1] + 1) & MASK32,
    "sub_minus_one": lambda a: (a[0] - a[1] - 1) & MASK32,
    "sub_plus_one": lambda a: (a[0] - a[1] + 1) & MASK32,
    "two_x_plus_y": lambda a: (((a[0] << 1) & MASK32) + a[1]) & MASK32,
    "two_x_minus_y": lambda a: (((a[0] << 1) & MASK32) - a[1]) & MASK32,
    "x_plus_two_y": lambda a: (a[0] + ((a[1] << 1) & MASK32)) & MASK32,
    "xor_or_diff": lambda a: ((a[0] | a[1]) - (a[0] & a[1])) & MASK32,
    "avg_floor_carryless": lambda a: (((a[0] & MASK32) + (a[1] & MASK32)) >> 1) & MASK32,
    "avg_ceil_carryless": lambda a: (((a[0] & MASK32) + (a[1] & MASK32) + 1) >> 1) & MASK32,
    "three_x_plus_y": lambda a: ((a[0] * 3) + a[1]) & MASK32,
}


def times_x_tree(k: int) -> tuple:
    cur: tuple = ("BVar", 0)
    for _ in range(k - 1):
        cur = ("BAdd", ("BVar", 0), cur)
    return cur


def atom_sum_tree(atom_idx: int, count: int) -> tuple:
    atom = we.TRACK_B_ATOMS[atom_idx]
    cur = atom
    for _ in range(count - 1):
        cur = ("BAdd", cur, atom)
    return cur


def bit_expr_size(e: tuple) -> int:
    if e[0] in ("BVar", "BZero", "BOne"):
        return 1
    return 1 + sum(bit_expr_size(child) for child in e[1:])


def bit_expr_span(e: tuple) -> int:
    if e[0] in ("BVar", "BZero", "BOne"):
        return 0
    return 1 + max(bit_expr_span(child) for child in e[1:])


def cert_kind_and_steps(cert_source: str) -> tuple[str, int]:
    """Extract top-level BitCert constructor name and total ShiftStep count from AST."""
    root = we.parse(cert_source, 131072)

    def node_kind(node: ast.AST) -> str:
        if isinstance(node, ast.Call):
            return we.tag(node.func, "BitCert")
        return we.tag(node, "BitCert")

    def count_steps(node: ast.AST) -> int:
        if not isinstance(node, ast.Call):
            return 0
        kind = we.tag(node.func, "BitCert")
        if kind == "BShift":
            we.require(isinstance(node.args[2], ast.List), "BShift steps must be a list")
            return len(node.args[2].elts)
        if kind == "BSubCancel":
            return count_steps(node.args[2])
        if kind in ("BAddCong", "BSubCong", "BXorCong", "BAndCong"):
            return count_steps(node.args[0]) + count_steps(node.args[1])
        return 0

    return node_kind(root), count_steps(root)


def expected_certified_specs(max_k: int) -> dict[str, tuple[str, bool, int, tuple]]:
    """Independently build the expected certified spec table for `max_k`."""
    expected: dict[str, tuple[str, bool, int, tuple]] = {}
    for k in range(3, max_k + 1):
        if k & (k - 1) == 0:
            continue
        expected[f"mul_{k}x"] = ("constant_mul", k not in TRACK_B_MULTIPLIERS, k, times_x_tree(k))
    for name, (cat, op, k, atom_idx, atom_mul) in HYBRID_DEFS.items():
        if k > max_k:
            continue
        rhs = we.TRACK_B_ATOMS[atom_idx] if atom_mul == 1 else atom_sum_tree(atom_idx, atom_mul)
        expected[name] = (cat, True, k, (op, times_x_tree(k), rhs))
    return expected


def verify_report(data: dict) -> dict:
    max_k = data["max_k"]
    we.require(isinstance(max_k, int) and 3 <= max_k <= 129, f"invalid max_k: {max_k}")
    cert_block = data["certified_specs"]
    specs = cert_block["specs"]
    we.require(cert_block.get("all_self_checked") is True, "report claims all_self_checked != True")
    we.require(len(specs) == cert_block["total"], "certified_specs total count mismatch")

    expected_map = expected_certified_specs(max_k)
    seen_names: set[str] = set()
    builder = we.LinearProofBuilder()
    verified = 0
    recomputed_new = 0
    recomputed_sub_cancel_wins = 0
    max_steps = 0
    by_kind: dict[str, int] = {}
    top_savings = []

    for s in specs:
        for req_key in ("spec_disp", "impl_disp", "cert_disp"):
            if req_key not in s:
                raise RuntimeError(
                    f"report spec {s.get('name')!r} is missing {req_key!r}; "
                    "re-run `wire-discover` with `--include-certs`"
                )
        name = s["name"]
        we.require(name not in seen_names, f"duplicate spec {name}")
        we.require(name in expected_map, f"unexpected spec {name} for max_k={max_k}")
        seen_names.add(name)
        exp_cat, exp_new, exp_k, exp_spec_t = expected_map[name]

        we.require(s["checked"] is True, f"spec {name} not self-checked")
        we.require(s["category"] == exp_cat, f"category mismatch for {name}")
        we.require(s["k"] == exp_k, f"k mismatch for {name}")
        we.require(s["is_new"] is exp_new, f"is_new mismatch for {name}")

        spec_t = we.tree(s["spec_disp"], "BitExpr", 1)
        impl_t = we.tree(s["impl_disp"], "BitExpr", 1)
        we.require(spec_t == exp_spec_t, f"spec_disp mismatch for {name}")

        spec_sz = bit_expr_size(spec_t)
        impl_sz = bit_expr_size(impl_t)
        impl_sp = bit_expr_span(impl_t)
        we.require(s["spec_size"] == spec_sz, f"spec_size mismatch for {name}")
        we.require(s["impl_size"] == impl_sz, f"impl_size mismatch for {name}")
        we.require(s["impl_span"] == impl_sp, f"impl_span mismatch for {name}")

        we.parse_bit_cert(s["cert_disp"], spec_t, impl_t, builder=builder)
        we.verify_bitexpr_oracle(name, 1, spec_t, impl_t)

        kind, steps = cert_kind_and_steps(s["cert_disp"])
        we.require(kind == s["cert_kind"], f"cert_kind mismatch for {name}: {kind} vs {s['cert_kind']}")
        we.require(steps == s["trace_steps"], f"trace_steps mismatch for {name}: {steps} vs {s['trace_steps']}")

        verified += 1
        if exp_new:
            recomputed_new += 1
        max_steps = max(max_steps, steps)
        by_kind[kind] = by_kind.get(kind, 0) + 1
        if s.get("shift_only_size") is not None and impl_sz < s["shift_only_size"]:
            recomputed_sub_cancel_wins += 1
            top_savings.append((
                s["shift_only_size"] - impl_sz,
                spec_sz - impl_sz,
                name,
                s["shift_only_size"],
                impl_sz,
                s["program"],
                kind,
                steps,
            ))

    we.require(seen_names == set(expected_map), "missing expected certified specs")
    we.require(
        recomputed_new == cert_block["new_beyond_22_archive"],
        f"new_beyond_22_archive mismatch: {recomputed_new} vs {cert_block['new_beyond_22_archive']}",
    )
    we.require(
        recomputed_sub_cancel_wins == cert_block["sub_cancel_strict_wins"],
        f"sub_cancel_strict_wins mismatch: {recomputed_sub_cancel_wins} vs {cert_block['sub_cancel_strict_wins']}",
    )

    # Validate all discovered superoptimizer programs and mined rewrite rules.
    programs_verified = 0
    rules_oracle_verified = 0
    rules_cert_verified = 0
    extra_unary_inputs = [(x,) for x in we.EXAMPLE_INPUTS_1] + [(0x12345678,), (0x9E3779B9,), (0xDEADBEEF,)]
    extra_binary_inputs = list(we.EXAMPLE_INPUTS_2) + [(0xF0F0F0F0, 0x0FF00FF0), (0x9E3779B9, 0xBF58476D)]

    for block_key, exp_arity, oracles, inputs in (
        ("unary_superopt", 1, EXTENDED_UNARY_ORACLES, extra_unary_inputs),
        ("binary_superopt", 2, EXTENDED_BINARY_ORACLES, extra_binary_inputs),
    ):
        blk = data[block_key]
        we.require(blk["arity"] == exp_arity, f"{block_key} arity mismatch")
        progs = blk["programs"]
        we.require(len(progs) == blk["total_targets"], f"{block_key} total_targets mismatch")
        seen_progs: set[str] = set()
        solved_count = 0
        for p in progs:
            pname = p["name"]
            we.require(pname in oracles and pname not in seen_progs, f"unexpected/dup program {pname}")
            seen_progs.add(pname)
            we.require(p["arity"] == exp_arity, f"program {pname} arity mismatch")
            if p["solved"]:
                we.require(isinstance(p["disp_expr"], str), f"missing disp_expr for solved {pname}")
                expr_t = we.tree(p["disp_expr"], "BitExpr", exp_arity)
                we.require(p["size"] == bit_expr_size(expr_t), f"size mismatch for {pname}")
                we.require(p["span"] == bit_expr_span(expr_t), f"span mismatch for {pname}")
                oracle = oracles[pname]
                for vals in inputs:
                    got = we.eval_bitexpr(expr_t, vals)
                    want = oracle(vals)
                    we.require(got == want, f"program oracle mismatch for {pname} on {vals}: {got:#x} != {want:#x}")
                solved_count += 1
                programs_verified += 1
        we.require(seen_progs == set(oracles), f"{block_key} target coverage mismatch")
        we.require(solved_count == blk["solved"], f"{block_key} solved count mismatch")

        rules = blk["rules"]
        we.require(len(rules) == blk["rules_discovered"], f"{block_key} rules_discovered mismatch")
        blk_cert_rules = 0
        for r in rules:
            lhs_t = we.tree(r["lhs_disp"], "BitExpr", exp_arity)
            rhs_t = we.tree(r["rhs_disp"], "BitExpr", exp_arity)
            lhs_sz = bit_expr_size(lhs_t)
            rhs_sz = bit_expr_size(rhs_t)
            we.require(r["lhs_size"] == lhs_sz and r["rhs_size"] == rhs_sz, f"rule size mismatch for {r['lhs']}")
            we.require(r["size_saved"] == lhs_sz - rhs_sz and r["size_saved"] > 0, f"rule size_saved mismatch")
            we.verify_bitexpr_oracle(f"rule_{r['lhs']}", exp_arity, lhs_t, rhs_t)
            rules_oracle_verified += 1
            if r["certifiable"]:
                we.parse_bit_cert(r["cert_disp"], lhs_t, rhs_t)
                rkind, _ = cert_kind_and_steps(r["cert_disp"])
                we.require(rkind == r["cert_kind"], f"rule cert_kind mismatch for {r['lhs']}")
                blk_cert_rules += 1
                rules_cert_verified += 1
        we.require(blk_cert_rules == blk["rules_certifiable"], f"{block_key} rules_certifiable mismatch")

    top_savings.sort(reverse=True)
    return dict(
        certified_specs_verified=verified,
        certified_specs_total=len(specs),
        new_beyond_22_archive=recomputed_new,
        sub_cancel_strict_wins=recomputed_sub_cancel_wins,
        max_trace_steps=max_steps,
        linear_proof_decls=len(builder.decls),
        needs_bit_cert_fallback=builder.needs_bit_cert,
        by_cert_kind=by_kind,
        programs_verified=programs_verified,
        rules_oracle_verified=rules_oracle_verified,
        rules_cert_verified=rules_cert_verified,
        top_sub_cancel_savings=top_savings[:12],
    )


def format_run_summary(label: str, data: dict) -> dict:
    u, b, c = data["unary_superopt"], data["binary_superopt"], data["certified_specs"]
    return dict(
        label=label,
        threads=data["threads"],
        total_ms=round(data["total_wall_ns"] / 1e6, 2),
        combined_candidates=data["combined_candidates"],
        combined_candidates_per_sec=data["combined_candidates_per_sec"],
        certified_total=c["total"],
        certified_wall_ms=round(c["wall_ns"] / 1e6, 2),
        unary=dict(
            candidates=u["candidates_tested"],
            wall_ms=round(u["wall_ns"] / 1e6, 2),
            candidates_per_sec=u["candidates_per_sec"],
            effective_cores=u["effective_cores"],
            solved=f"{u['solved']}/{u['total_targets']}",
            capped=u["capped"],
            rules=u["rules_discovered"],
            rules_certifiable=u["rules_certifiable"],
            buckets=u["bucket_sizes"],
        ),
        binary=dict(
            candidates=b["candidates_tested"],
            wall_ms=round(b["wall_ns"] / 1e6, 2),
            candidates_per_sec=b["candidates_per_sec"],
            effective_cores=b["effective_cores"],
            solved=f"{b['solved']}/{b['total_targets']}",
            capped=b["capped"],
            rules=b["rules_discovered"],
            rules_certifiable=b["rules_certifiable"],
            buckets=b["bucket_sizes"],
        ),
    )


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("report", type=Path, help="path to wire-discover JSON report")
    parser.add_argument("--compare", type=Path, nargs="*", default=[],
                        help="additional reports (e.g. 1T, 4T) to print scaling table")
    parser.add_argument("--show-discoveries", action="store_true",
                        help="also print discovered programs and sample rules")
    args = parser.parse_args()
    data = json.loads(args.report.read_text())
    out = dict(verification=verify_report(data))
    runs = []
    for p in args.compare:
        d = json.loads(p.read_text())
        runs.append(format_run_summary(f"{d['threads']}T", d))
    runs.append(format_run_summary(f"{data['threads']}T", data))
    out["scaling"] = runs
    if args.show_discoveries:
        out["unary_programs"] = [
            dict(name=p["name"], size=p["size"], program=p["program"])
            for p in data["unary_superopt"]["programs"]
        ]
        out["binary_programs"] = [
            dict(name=p["name"], size=p["size"], program=p["program"])
            for p in data["binary_superopt"]["programs"]
        ]
        out["sample_unary_rules"] = [
            dict(lhs=r["lhs"], rhs=r["rhs"], saved=r["size_saved"], cert=r["certifiable"])
            for r in data["unary_superopt"]["rules"][:25]
        ]
        out["sample_binary_rules"] = [
            dict(lhs=r["lhs"], rhs=r["rhs"], saved=r["size_saved"], cert=r["certifiable"])
            for r in data["binary_superopt"]["rules"][:25]
        ]
    print(json.dumps(out, indent=2))


if __name__ == "__main__":
    main()
