#!/usr/bin/env python
"""Measure how often `Keeps.auto` finds a proof for a true law about a real library function.

Each law is its own module. False laws are controls: each must be rejected by the kernel, not just time out.
usage: scripts/keeps-coverage.py [--compiler PATH] [--jobs N] [--timeout S] [--only REGEX]
"""

import argparse
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[1]
A, B, N = "Any", "Bool", "Nat"
L, O, R, E = "List(Any)", "Option(Any)", "Result(Any, Any)", "Either(Any, Any)"


def eq(ty):
    """An argument that must be equal on both sides."""
    return ty, "Eq"


def fn(args, res):
    """A function argument that must be equal at every input."""
    ty, rel = f"{args[-1]} -> {res}", f"Pointwise({args[-1]}, {res})"
    for a in reversed(args[:-1]):
        rel, ty = f"Under({a}, {ty}, {rel})", f"{a} -> {ty}"
    return f"({ty})", rel


NN = fn([N], N)
# Equal data and pointwise-equal functions give equal results.
HIGHER_ORDER = [
    ("List.map", [eq(L), fn([A], A)], L), ("List.flat_map", [eq(L), fn([A], L)], L),
    ("List.filter", [eq(L), fn([A], B)], L), ("List.filter_map", [eq(L), fn([A], O)], L),
    ("List.find", [eq(L), fn([A], B)], O), ("List.all", [eq(L), fn([A], B)], B), ("List.any", [eq(L), fn([A], B)], B),
    ("List.rfold", [eq(L), eq(A), fn([A, A], A)], A), ("List.fold", [eq(L), eq(A), fn([A, A], A)], A),
    ("List.traverse", [eq(L), fn([A], L)], "List(List(Any))"),
    ("Option.map", [eq(O), fn([A], A)], O), ("Option.and_then", [eq(O), fn([A], O)], O),
    ("Option.filter", [eq(O), fn([A], B)], O), ("Option.unwrap_or_else", [eq(O), fn(["Unit"], A)], A),
    ("Option.or_else", [eq(O), fn(["Unit"], O)], O), ("Option.ok_or_else", [eq(O), fn(["Unit"], A)], R),
    ("Result.map", [eq(R), fn([A], A)], R), ("Result.map_err", [eq(R), fn([A], A)], R),
    ("Result.and_then", [eq(R), fn([A], R)], R), ("Result.or_else", [eq(R), fn([A], R)], R),
    ("Result.unwrap_or_else", [eq(R), fn([A], A)], A),
    ("Either.map", [eq(E), fn([A], A)], E), ("Either.map_left", [eq(E), fn([A], A)], E),
    ("Either.bimap", [eq(E), fn([A], A), fn([A], A)], E), ("Either.fold", [eq(E), fn([A], A), fn([A], A)], A),
    ("option_map(Nat, Nat)", [NN, eq("OptionT(Nat)")], "OptionT(Nat)", "data"),
    ("result_map(Nat, Nat, Bool)", [NN, eq("ResultT(Nat, Bool)")], "ResultT(Nat, Bool)", "data"),
    ("either_elim(Nat, Bool, Nat)", [NN, fn([B], N), eq("EitherT(Nat, Bool)")], N, "data"),
    ("list_map_nat", [NN, eq("List(Nat)")], "List(Nat)", "data"),
    ("compose(Nat, Nat, Nat)", [NN, NN, eq(N)], N, "base"),
    ("stream_map(Nat, Nat)", [NN, ("Stream(Nat)", "Pointwise(Nat, Nat)"), eq(N)], N, "meta/guarded"),
]
FIRST_ORDER = [
    ("List.append", [eq(L), eq(L)], L), ("List.rev", [eq(L)], L), ("List.take", [eq(L), eq(N)], L),
    ("List.get", [eq(L), eq(N)], O), ("Nat.add", [eq(N), eq(N)], N), ("Nat.mul", [eq(N), eq(N)], N),
]
# The first half of the output must not depend on the second half of the input.
PUBLIC = [
    ("Nat.add", N, "(Nat.add(p.fst, 2), Nat.add(p.fst, p.snd))"),
    ("Nat.mul", N, "(Nat.mul(p.fst, p.fst), Nat.mul(p.snd, p.fst))"),
    ("Nat.sub", N, "(Nat.sub(p.fst, 3), Nat.sub(p.snd, p.fst))"),
    ("Nat.max", N, "(Nat.max(p.fst, 3), Nat.max(p.snd, p.fst))"),
    ("Nat.pow", N, "(Nat.pow(2, p.fst), Nat.pow(p.snd, 2))"),
    ("Nat.lt", N, "(if (Nat.lt(p.fst, 9)) { p.fst } else { 9 }, p.snd)"),
    ("List.rev", L, "(List.rev(p.fst), succ(p.snd))"),
    ("List.append", L, "(List.append(p.fst, p.fst), List.len(p.fst))"),
    ("List.take", L, "(List.take(p.fst, 2), p.snd)"),
    ("List.map", L, "(List.map(p.fst, {x} => (x, x)), p.snd)"),
    ("branch on public", N, "if (is_zero(p.fst)) { (1, p.snd) } else { (2, 0) }"),
    ("branch on secret", N, "if (is_zero(p.snd)) { (p.fst, 1) } else { (p.fst, 0) }"),
]
LEAKS = [
    ("swap", N, "(p.snd, p.fst)"), ("add", N, "(Nat.add(p.fst, p.snd), 0)"), ("mul", N, "(Nat.mul(p.fst, p.snd), 0)"),
    ("branch", N, "if (is_zero(p.snd)) { (1, 0) } else { (2, 0) }"), ("take", L, "(List.take(p.fst, p.snd), 0)"),
]


def library_law(name, args, res, module=None):
    ty, rel = res, "Eq"
    for arg_ty, arg_rel in reversed(args[1:]):
        rel, ty = f"Respects({arg_ty}, {ty}, {arg_rel}, {rel})", f"{arg_ty} -> {ty}"
    law = f"{args[0][0]}, {ty}, {args[0][1]}, {rel}"
    extra = f'open use "lib/{module}.disp"\n' if module else ""
    return f"{extra}law : Keeps({law}, {name}) := Keeps.auto({law})\n"


def public_law(ty, body):
    return f"f : Pair({ty}, Nat) -> Pair({ty}, Nat) keeps Low({ty}, Nat) => Low({ty}, Nat) := {{p}} => {body}\n"


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--compiler", type=Path, default=ROOT / ".disp-cache/native/disp")
    ap.add_argument("--jobs", type=int, default=4)
    ap.add_argument("--timeout", type=int, default=120)
    ap.add_argument("--only", default="", help="regex over 'group name'")
    args = ap.parse_args()
    laws = [("higher-order", r[0], library_law(*r)) for r in HIGHER_ORDER]
    laws += [("first-order", r[0], library_law(*r)) for r in FIRST_ORDER]
    laws += [("public", n, public_law(ty, body)) for n, ty, body in PUBLIC]
    laws += [("leak", n, public_law(ty, body)) for n, ty, body in LEAKS]
    laws = [x for x in laws if re.search(args.only, f"{x[0]} {x[1]}")]
    env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_TIMEOUT="0", DISP_MEM_MAX=os.environ.get("DISP_MEM_MAX", "2G"))
    # `capped.sh` drops its own time limit when this script already runs inside another cap.
    command = ["timeout", "-k", "5", f"{args.timeout}s", ROOT / "scripts/capped.sh", args.compiler.resolve(), "test"]
    with TemporaryDirectory(prefix="keeps-coverage-") as tmp:
        def check(item):
            i, (_, _, source) = item
            Path(tmp, f"law{i}.disp").write_text(f'open use "lib/std.disp"\nopen use "lib/meta/keeps.disp"\n{source}')
            Path(tmp, f"law{i}.test.disp").write_text(f'open use "lib/surface.disp"\nopen use "law{i}.disp"\ntest 1 = 1\n')
            run = subprocess.run([*command, f"{tmp}/law{i}.test.disp"], capture_output=True, text=True, env=env, cwd=ROOT)
            if run.returncode == 0:
                return "proved"
            bad = re.search(r"kernel verification failed: (.*)", run.stdout + run.stderr)
            if bad:
                # `f` alone means the checker could not even type the function, before any law.
                return "not proved" if bad[1] in ("law", "f_keeps") else f"function not typed ({bad[1]})"
            if run.returncode in (124, 137, 143):
                return "timed out"
            if "evaluator stack limit" in run.stdout + run.stderr:
                return "ran out of stack"
            return "error: " + (run.stdout + run.stderr).strip()[-200:].replace("\n", " ")
        with ThreadPoolExecutor(args.jobs) as pool:
            results = list(pool.map(check, enumerate(laws)))
    groups = {}
    for (group, name, _), result in zip(laws, results):
        groups.setdefault(group, []).append(result)
        if result != ("not proved" if group == "leak" else "proved"):
            print(f"  {group} · {name}: {result}")
    for group, found in groups.items():
        proved, rejected = found.count("proved"), found.count("not proved")
        if group == "leak":
            print(f"false laws: {proved} accepted, {rejected} rejected, {len(found) - proved - rejected} undecided")
        else:
            print(f"{group}: {proved}/{len(found)} proved")
    controls_ok = all(r == "not proved" for r in groups.get("leak", []))
    return 0 if controls_ok and not any(r.startswith("error") for r in results) else 1


if __name__ == "__main__":
    sys.exit(main())
