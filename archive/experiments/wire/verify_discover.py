#!/usr/bin/env python
"""Independently verify `disp-wire wire-discover --include-certs` JSON receipts via `wire_evolve`."""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import wire_evolve as we


def verify_report(data: dict) -> dict:
    cert_block = data["certified_specs"]
    specs = cert_block["specs"]
    builder = we.LinearProofBuilder()
    verified = 0
    max_steps = 0
    by_kind: dict[str, int] = {}
    top_savings = []

    for s in specs:
        spec_t = we.tree(s["spec_disp"], "BitExpr", 1)
        impl_t = we.tree(s["impl_disp"], "BitExpr", 1)
        we.parse_bit_cert(s["cert_disp"], spec_t, impl_t, builder=builder)
        we.verify_bitexpr_oracle(s["name"], 1, spec_t, impl_t)
        verified += 1
        max_steps = max(max_steps, s["trace_steps"])
        kind = s["cert_kind"]
        by_kind[kind] = by_kind.get(kind, 0) + 1
        if s.get("shift_only_size") is not None and s["impl_size"] < s["shift_only_size"]:
            top_savings.append((
                s["shift_only_size"] - s["impl_size"],
                s["spec_size"] - s["impl_size"],
                s["name"],
                s["shift_only_size"],
                s["impl_size"],
                s["program"],
                s["cert_kind"],
                s["trace_steps"],
            ))

    # Also validate every certifiable discovered rewrite rule.
    rules_cert_verified = 0
    for block_key in ("unary_superopt", "binary_superopt"):
        blk = data[block_key]
        arity = blk["arity"]
        for r in blk["rules"]:
            lhs_t = we.tree(r["lhs_disp"], "BitExpr", arity)
            rhs_t = we.tree(r["rhs_disp"], "BitExpr", arity)
            we.verify_bitexpr_oracle(f"rule_{r['lhs']}", arity, lhs_t, rhs_t)
            if r["certifiable"]:
                we.parse_bit_cert(r["cert_disp"], lhs_t, rhs_t)
                rules_cert_verified += 1

    top_savings.sort(reverse=True)
    return dict(
        certified_specs_verified=verified,
        certified_specs_total=len(specs),
        new_beyond_22_archive=cert_block["new_beyond_22_archive"],
        sub_cancel_strict_wins=cert_block["sub_cancel_strict_wins"],
        max_trace_steps=max_steps,
        linear_proof_decls=len(builder.decls),
        needs_bit_cert_fallback=builder.needs_bit_cert,
        by_cert_kind=by_kind,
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
