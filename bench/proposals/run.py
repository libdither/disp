#!/usr/bin/env python
"""Compare local and external policy learning, then race two policies on new targets."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from perf import CAPPED, sha256_file

# Keep the final race disjoint from the optimizer's own validation and transfer sets.
TRAIN = ["lib/data/parser.disp:p_err"]
VALIDATE = ["lib/raw_util.disp:raw_len"]
TRANSFER = ["lib/nat.disp:Nat.dist", "lib/nat.disp:Nat.dbl"]
RACE = ["lib/raw_util.disp:" + f for f in ("raw_nat_add", "raw_rev", "raw_nat_mul", "raw_mem")]
ID = r"[a-f0-9]{64}"
GROUPS = {"training": TRAIN, "validation": VALIDATE, "heldout": TRANSFER}


def read_object(directory: Path, kind: str, key: str) -> bytes:
    if not re.fullmatch(ID, key):
        raise ValueError(f"invalid {kind} id")
    data = (directory / key).read_bytes()
    if hashlib.sha256(kind.encode() + b":" + data).hexdigest() != key:
        raise ValueError(f"invalid {kind} contents")
    return data


def inputs(lines: list[str]) -> dict:
    groups = {}
    seen = set()
    for label, targets in GROUPS.items():
        [row] = [line for line in lines if line.startswith(label + " ")]
        fields = [token.rsplit("=", 1) for token in row.split()[1:]]
        if [name for name, _ in fields] != [t.split(":")[-1] for t in targets]:
            raise ValueError(f"incorrect {label} cohort")
        for _, key in fields:
            if not re.fullmatch(ID, key) or key in seen:
                raise ValueError("invalid or reused program")
            seen.add(key)
        groups[label] = dict(fields)
    return groups


def receipt(directory: Path, key: str):
    summary, desc, detail = read_object(directory, "experiment", key).decode().splitlines()
    rows = read_object(directory, "measurements", detail).decode().splitlines()
    if not summary.endswith(" measurements=" + detail) or rows[0] != desc:
        raise ValueError("measurements disagree with the experiment")
    if "prior=-" not in rows:
        raise ValueError("expected a fresh learning store")
    return summary, rows, inputs(rows)


def verify_response(directory: Path, source: str, proposed: list[str]):
    request_id, _, data = read_object(directory, "response", source).decode().partition("\n")
    read_object(directory, "request", request_id)
    # Strategy.learn evaluates shorter encodings first, retaining the order of ties.
    if sorted(data.splitlines(), key=len) != proposed:
        raise ValueError("evaluated policies differ from the external response")


def run(args, directory, flags):
    command = [CAPPED, "timeout", "--kill-after=5s", str(args.timeout), args.disp, "opt", "--recursive",
               f"--state-dir={directory}", f"--fuel={args.fuel}", f"--time-ms={(args.timeout-5)*1000}", *flags]
    env = dict(os.environ, DISP_ROOT=str(args.root), DISP_MEM_MAX=args.mem_max,
               DISP_SWAP_MAX="192M", DISP_TIMEOUT="0")
    t0 = perf_counter_ns()
    proc = subprocess.run(command, cwd=args.root, env=env, text=True, capture_output=True, check=False)
    elapsed = perf_counter_ns() - t0
    last = proc.stdout.rstrip().rpartition("\n")[2]
    if proc.returncode and not (proc.returncode == 1 and last.startswith("rejected reason=")):
        raise RuntimeError(f"optimizer exited {proc.returncode}: {(proc.stdout + proc.stderr)[-1500:]}")
    return proc.stdout, elapsed


def learn(args, trial, arm):
    directory = args.store / f"{arm}{trial}"
    directory.mkdir(parents=True, exist_ok=False)
    flags = [f"--{split}-target={t}" for split, items in (
        ("train", TRAIN), ("validation", VALIDATE), ("heldout", TRANSFER)
    ) for t in items]
    if arm == "model":
        flags += ["--external-only", f"--llm={args.llm}", *(f"--llm-arg={a}" for a in args.llm_arg)]
    out, wall = run(args, directory, flags)
    key = (directory / "latest").read_text().strip()
    summary, rows, groups = receipt(directory, key)
    if summary != out.splitlines()[-1]:
        raise ValueError("experiment summary disagrees with the saved receipt")
    response = re.search(rf"^response ({ID}) accepted for validation$", out, re.M)
    source = response[1] if response else "local"
    if bool(response) != (arm == "model") or "response=" + source not in rows:
        raise ValueError("unexpected proposal source")
    proposed = re.findall(r"^proposal (\S+) ", out, re.M)
    if not proposed or len(proposed) != len(set(proposed)):
        raise ValueError("empty or duplicate proposal batch")
    if proposed != [row.split()[1] for row in rows if row.startswith("proposal ")]:
        raise ValueError("proposal order differs from saved measurements")
    if response:
        verify_response(directory, source, proposed)
    remaining = re.search(r" remaining=(\d+) ", summary)
    if not remaining or not 0 <= int(remaining[1]) < args.fuel:
        raise ValueError("invalid remaining budget")
    selected = re.search(r"^selected (\S+)$", out, re.M)
    active = (directory / "active").is_file()
    if active != summary.startswith("promoted "):
        raise ValueError("receipt disagrees with promotion")
    return dict(arm=arm, store=directory.name, wall_ns=wall, receipt=key, promoted=active, inputs=groups,
                response=response[1] if response else None, proposals=proposed, spent=args.fuel - int(remaining[1]),
                selected=selected[1] if selected else None, summary=summary,
                transfer_ns=dict((t, int(s)) for t, s in re.findall(r"^transfer (\S+) median_saving_ns=(\d+)$", out, re.M)))


def apply(args, directory, targets):
    active = (directory / "active").read_text().strip()
    parent, policy, key = read_object(directory, "policy", active).decode().splitlines()
    summary, evidence, groups = receipt(directory, key)
    if parent != "-" or not summary.startswith("promoted ") or "selected " + policy not in evidence:
        raise ValueError("expected a policy promoted from the default")
    seen = {h for cohort in groups.values() for h in cohort.values()}
    out, wall = run(args, directory, [f"--target={t}" for t in targets])
    rows = {}
    for name, used, choice, view, body, elapsed in re.findall(
        rf"^solved (\S+) policy=(\S+) choices=(\S+) view=({ID}) body=({ID}) search_ns=(\d+)$", out, re.M
    ):
        source, arity, label, code, constants = read_object(directory, "view", view).decode().splitlines()
        if (used, label, code) != (policy, choice, body):
            raise ValueError("view disagrees with optimizer output")
        if name in rows or source in seen or not re.fullmatch(ID, source):
            raise ValueError("invalid or reused race target")
        seen.add(source)
        read_object(directory, "body", code)
        read_object(directory, "constants", constants)
        rows[name] = dict(policy=policy, choice=choice, search_ns=int(elapsed),
                          input=source, arity=int(arity), body=body, constants=constants)
    if list(rows) != [t.split(":")[-1] for t in targets]:
        raise ValueError(f"missing or reordered target: {out[-500:]}")
    return dict(store=directory.name, wall_ns=wall, receipt=key, inputs=groups, targets=rows)


def main():
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--disp", type=Path, required=True, help="ELF built with self-build --with-optimizer")
    ap.add_argument("--root", type=Path, default=ROOT)
    ap.add_argument("--repeat", type=int, default=2, help="alternating pairs")
    ap.add_argument("--timeout", type=int, default=360)
    ap.add_argument("--mem-max", default="3G")
    ap.add_argument("--fuel", type=int, default=512)
    ap.add_argument("--cpu", type=int, default=min(os.sched_getaffinity(0)))
    sub = ap.add_subparsers(dest="mode", required=True)
    learn_cmd = sub.add_parser("learn")
    learn_cmd.add_argument("--store", type=Path, required=True, help="parent for fresh per-arm stores")
    learn_cmd.add_argument("--llm", required=True)
    learn_cmd.add_argument("--llm-arg", action="append", default=[])
    race = sub.add_parser("race")
    race.add_argument("stores", nargs=2, type=Path, metavar="STORE")
    args = ap.parse_args()
    args.root, args.disp = args.root.resolve(), args.disp.resolve()
    if args.repeat < 1 or not 5 < args.timeout <= 86405 or not 1 <= args.fuel <= 65535:
        ap.error("need positive repeat, timeout in 6..86405 and fuel in 1..65535")
    if not args.disp.is_file() or not os.access(args.disp, os.X_OK):
        ap.error("need an executable optimizer")
    with args.disp.open("rb") as executable:
        if executable.read(4) != b"\x7fELF":
            ap.error("pass the packed optimizer executable directly")
    if args.cpu not in os.sched_getaffinity(0):
        ap.error("unavailable CPU")
    os.sched_setaffinity(0, {args.cpu})
    if args.mode == "learn":
        args.store = args.store.resolve()
    else:
        args.stores = [p.resolve() for p in args.stores]
        if args.stores[0] == args.stores[1]:
            ap.error("need two distinct stores")
    info = dict(mode=args.mode, fuel=args.fuel, timeout_s=args.timeout, cpu=args.cpu,
                executable_sha256=sha256_file(args.disp))
    for trial in range(1, args.repeat + 1):
        order = [0, 1] if trial % 2 else [1, 0]
        if args.mode == "learn":
            rows = [learn(args, trial, ("local", "model")[i]) for i in order]
            equal = (len(rows[0]["proposals"]) == len(rows[1]["proposals"]) and
                     rows[0]["inputs"] == rows[1]["inputs"])
            overlap = sorted(set(rows[0]["proposals"]).intersection(rows[1]["proposals"]))
            print(json.dumps(dict(info, trial=trial, arms=rows, equal_slots=equal, overlap=overlap)), flush=True)
            if not equal:
                raise ValueError("proposals were not evaluated under matching budgets")
        else:
            targets = RACE if trial % 2 else list(reversed(RACE))
            rows = [apply(args, args.stores[i], targets) for i in order]
            a, b = (row["targets"] for row in rows)
            same = rows[0]["inputs"] == rows[1]["inputs"] and all(
                a[n][k] == b[n][k] for n in a for k in ("input", "arity", "body", "constants"))
            print(json.dumps(dict(info, trial=trial, arms=rows, identical=same)), flush=True)
            if not same:
                raise ValueError("different views, speed comparison invalid")


if __name__ == "__main__":
    main()
