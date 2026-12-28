#!/usr/bin/env python
"""Reproduce the offline transfer experiment. Disp makes every search and promotion decision."""

import argparse
from hashlib import sha256
import json
from pathlib import Path
import re
from statistics import median
import subprocess
import sys
from time import monotonic_ns

ROOT = Path(__file__).resolve().parents[1]
ROUNDS = [
    {
        "train": ["raw_util:raw_len", "raw_util:raw_nat_add"],
        "validation": ["raw_util:raw_rev", "list:reverse"],
        "heldout": ["nat:Nat.halve", "nat:Nat.min", "frontend/state:st_mem", "raw_util:raw_str_concat"],
    },
    {
        "train": ["raw_util:raw_len", "list:reverse", "raw_util:raw_nat_add"],
        "validation": ["raw_util:raw_rev", "list:length"],
        "heldout": ["raw_util:raw_assoc_lookup", "raw_util:raw_list_set_at", "raw_util:raw_nat_to_str"],
    },
]


def invoke(compiler, *argv, seconds=700):
    env = {"PWD": str(ROOT), "DISP_ROOT": str(ROOT), "PATH": "/nonexistent"}
    start = monotonic_ns()
    r = subprocess.run([compiler, *argv], text=True, stdout=subprocess.PIPE,
                       timeout=seconds, env=env, cwd=ROOT)
    elapsed = monotonic_ns() - start
    print(r.stdout, end="", flush=True)
    if r.returncode and (r.returncode != 1 or not re.search(r"^rejected ", r.stdout, re.M)):
        raise SystemExit(f"{argv[0]} exited {r.returncode}")
    return r.stdout, elapsed


def summarize(log, cohort, elapsed):
    decision = re.search(r"^(promoted|rejected) reason=(.*?) cost_ns=(\d+) saving_ns=(\d+) "
                         r"expected_uses=(\d+).* measurements=([0-9a-f]{64})$", log, re.M)
    if not decision:
        raise ValueError("missing search decision")
    status, reason, cost, gain, uses, evidence = decision.groups()
    rows = {}
    for name, old, new, first, digest in re.findall(
            r"^pair (\S+) old_ns=(\d+) new_ns=(\d+) old_first=([01]) identical=([a-f0-9]{64})$", log, re.M):
        row = rows.setdefault(name, {"sha256": digest, "pairs_ns": []})
        if digest != row["sha256"] or int(first) != 1 - len(row["pairs_ns"]) % 2:
            raise ValueError(f"inconsistent artifact or pair order for {name}")
        row["pairs_ns"].append([int(old), int(new)])
    selected = re.search(r"^selected (\S+)$", log, re.M)
    if status == "promoted":
        if set(rows) != {s.split(":")[1] for s in cohort["heldout"]} or not selected:
            raise ValueError("incomplete transfer")
        total = 0
        for name, row in rows.items():
            pairs = row["pairs_ns"]
            if len(pairs) != 5 or sum(b < a for a, b in pairs) < 4 or sum(20*b <= 19*a for a, b in pairs) < 3:
                raise ValueError(f"unconfirmed gain on {name}")
            total += median(a - b for a, b in pairs)
        if total != int(gain) or total * int(uses) <= int(cost):
            raise ValueError("unpaid study")
    return {
        "split": cohort, "decision": status, "reason": reason, "measurements": evidence,
        "proposals": re.findall(r"^proposal (.+)$", log, re.M),
        "selected": selected[1] if selected else None, "transfer": rows,
        "cost_ns": int(cost), "median_saving_ns": int(gain), "expected_uses": int(uses),
        "process_ns": elapsed,
    }


# These fresh-process observations are made after promotion. They never
# participate in selection, pricing or the decision to promote.
CONFIRM = ["char:Char.is_ws", "parser:at_eof", "nat:Nat.max", "raw_util:raw_nth"]
OPTIMIZER = ["legacy_compiler/flywheel/policy:Policy.rank", "search/trial:Search.won", "legacy_compiler/flywheel/generation:generation_choose"]


def read_object(store, kind, key):
    if not re.fullmatch("[a-f0-9]{64}", key):
        raise ValueError(f"bad {kind} key")
    value = (store / key).read_bytes()
    if sha256(kind.encode() + b":" + value).hexdigest() != key:
        raise ValueError(f"invalid {kind} digest")
    return value


def confirm(compiler, directory, learned, cohort, filename):
    expected = [s.split(":")[1] for s in cohort]
    targets = [f"--target=lib/{s.replace(':', '.disp:')}" for s in cohort]
    store = directory / "state"
    prior = read_object(store, "history", (store / "seen").read_text()).decode().splitlines()
    recipes = {"full": "*BOIEAL/RXM", "learned": learned}
    artifacts = {}
    runs = []
    for i in range(5):
        pair = {}
        for key in (("full", "learned") if i % 2 == 0 else ("learned", "full")):
            path = directory / "full" if key == "full" else store
            log, elapsed = invoke(compiler, "opt", "--recursive", f"--state-dir={path}", *targets)
            timings = {}
            for name, policy, choice, view, body, ns in re.findall(
                    r"^solved (\S+) policy=(\S+) choices=(\S+) view=(\w+) body=(\w+) search_ns=(\d+)$", log, re.M):
                module, arity, label, code, table = read_object(path, "view", view).decode().splitlines()
                if policy != recipes[key] or choice != label or body != code or name in timings or not int(ns):
                    raise ValueError(f"inconsistent view for {name}")
                artifact = {
                    "module": module, "arity": int(arity),
                    "code_sha256": sha256(read_object(path, "body", body)).hexdigest(),
                    "constants_sha256": sha256(read_object(path, "constants", table)).hexdigest(),
                }
                if module in prior or artifacts.setdefault(name, artifact) != artifact:
                    raise ValueError(f"reused input or changed artifact for {name}")
                timings[name] = int(ns)
            if set(timings) != set(expected) or len({a["module"] for a in artifacts.values()}) != len(expected):
                raise ValueError("incomplete or duplicate confirmation targets")
            pair[key] = {"process_ns": elapsed, "search_ns": timings}
        runs.append(pair)
        report = {"compiler_sha256": sha256(compiler.read_bytes()).hexdigest(), "targets": cohort,
                  "policy": recipes, "artifacts": artifacts, "runs": runs}
        (directory / filename).write_text(json.dumps(report, indent=2) + "\n")
    gain = median(pair["full"]["process_ns"] - pair["learned"]["process_ns"] for pair in runs)
    print(f"confirmation median paired change {gain / 1e9:+.3f}s saved per complete command", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path, help="absolute or relative path to a native ELF")
    parser.add_argument("directory", type=Path, help="fresh directory for the study and report")
    parser.add_argument("--packed", action="store_true", help="use a prebuilt --with-optimizer compiler")
    parser.add_argument("--setup-ns", type=int, default=0, help="include prior setup cost in the first decision")
    parser.add_argument("--rounds", type=int, choices=(1, 2), default=2)
    parser.add_argument("--confirm", action="store_true", help="test the first saved policy on four more unseen functions")
    parser.add_argument("--confirm-optimizer", action="store_true", help="test that policy on the optimizer's own code")
    args = parser.parse_args()
    if args.setup_ns < 0:
        parser.error("negative setup cost")
    directory = args.directory.resolve()
    directory.mkdir(mode=0o700, parents=True)
    compiler = args.compiler.resolve()
    setup = args.setup_ns
    if not args.packed:
        dest = directory / "optimizer"
        _, cost = invoke(compiler, "self-build", "--with-optimizer", "-o", dest)
        dest.chmod(0o700)
        setup += cost
        compiler = dest
    report = {"compiler_sha256": sha256(compiler.read_bytes()).hexdigest(), "setup_ns": setup, "rounds": []}
    common = ["opt", "--recursive", f"--state-dir={directory / 'state'}"]
    for i, cohort in enumerate(ROUNDS[:args.rounds]):
        targets = [f"--{split}-target=lib/{spec.replace(':', '.disp:')}"
                   for split, items in cohort.items() for spec in items]
        log, elapsed = invoke(compiler, *common, *targets, f"--setup-ns={setup if i == 0 else 0}")
        row = summarize(log, cohort, elapsed)
        report["rounds"].append(row)
        (directory / "report.json").write_text(json.dumps(report, indent=2) + "\n")
        if row["decision"] != "promoted":
            return 1
        # Start a fresh process so an in-memory policy cannot masquerade as a saved generation.
        info, _ = invoke(compiler, *common, "--info")
        if not info.endswith(f" policy={row['selected']}\n"):
            raise ValueError("winner did not survive a restart")
        if args.confirm and i == 0:
            confirm(compiler, directory, row["selected"], CONFIRM, "confirmation.json")
        if args.confirm_optimizer and i == 0:
            confirm(compiler, directory, row["selected"], OPTIMIZER, "optimizer-targets.json")
    return 0


if __name__ == "__main__":
    sys.exit(main())
