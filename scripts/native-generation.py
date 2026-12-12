#!/usr/bin/env python
"""Bounded Linux experiment for a normal Disp self-build.

Run under scripts/capped.sh with DISP_TIMEOUT=1800. The compiler owns the
transformation. This independent driver measures, audits and publishes one
generation at a time. Re-run against the same store to search from its winner.
"""
import argparse
import fcntl
import hashlib
import json
import os
from pathlib import Path
import platform
import re
import shutil
from statistics import median
import struct
import subprocess
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
TRAIN = ("lint", "lib/frontend")
HELD_OUT = [("lint", "lib/tools"), ("lint", "lib/flywheel")]
CHECK = ("test", "core/kernel.test.disp", "core/power_kernels.test.disp")
PAIRS = 5
MARGIN = 0.05
WORD = struct.Struct("<4Q")
ABI = "disp-elf64-x86_64-v1"


def require(ok, msg):
    if not ok:
        raise ValueError(msg)


def digest(data):
    return hashlib.sha256(data).hexdigest()


def canonical(value):
    return json.dumps(value, sort_keys=True, separators=(",", ":")).encode()


def inputs():
    paths = [p for base in ("lib", "core") for p in (ROOT / base).rglob("*.disp")]
    paths += [ROOT / "core/kernel.lock.json", ROOT / "core/power_kernels.lock.json", Path(__file__).resolve()]
    return {str(p.relative_to(ROOT)): digest(p.read_bytes()) for p in sorted(paths)}


def target_cpu():
    fields = {"vendor_id", "cpu family", "model", "stepping", "flags"}
    first = Path("/proc/cpuinfo").read_text().split("\n\n", 1)[0]
    cpu = {"arch": platform.machine()}
    for line in first.splitlines():
        key, _, value = line.partition(":")
        if key.strip() in fields:
            cpu[key.strip()] = value.strip()
    return cpu


def names():
    cli = (ROOT / "lib/frontend/cli.disp").read_text()
    table = cli.split("raw CLI_SELF_JIT_TARGETS := [", 1)[1].split("]", 1)[0]
    return re.findall(r'"(\w+)"', table)


def descriptors(image, count):
    """Find the unique array of (function id, code VA, constants offset, flags)."""
    require(image[:6] == b"\x7fELF\x02\x01" and image[18:20] == b">\x00", "wrong ELF ABI")
    found = []
    # The first table's two reserved root words precede its first constant.
    for match in re.finditer(re.escape(struct.pack("<Q", 16)), image):
        start = match.start() - 16
        if start < 0 or start + count * WORD.size > len(image):
            continue
        rows = [WORD.unpack_from(image, start + i * WORD.size) for i in range(count)]
        tc = 16
        prev = 0x400000
        for fn, va, off, flags in rows:
            if not (0 < fn < 2**23 and prev < va < 0x400000 + start and off == tc
                    and 1 <= flags & 255 <= 6 and flags & 0xfe00 == 0 and flags < 2**32):
                break
            tc += max(1, flags >> 16) * 8
            prev = va
        else:
            found.append((start, rows))
    require(len(found) == 1, "missing or ambiguous compiler view table")
    return found[0]


def audit(before, after, views, name):
    """Exactly one policy bit may change. All code, roots and constants must match."""
    start, rows = descriptors(before, len(views))
    i = views.index(name)
    require(rows[i][3] & 0xffff == 1, "expected an uncached unary view")
    offset = start + i * WORD.size + 25
    expected = bytearray(before)
    expected[offset] = 1
    require(after == expected, "unexpected change outside the selected policy bit")
    return {"descriptor": start + i * WORD.size, "slot": i, "name": name,
            "root": rows[i][0], "code_address": rows[i][1], "constants": rows[i][2]}


def run(exe, args, profile=False):
    cmd = [str(exe), *map(str, args)]
    env = dict(os.environ, DISP_ROOT=str(ROOT))
    env.pop("DISP_ELF_PROFILE", None)
    env.pop("DISP_ELF_GC_THRESHOLD", None)
    env.pop("DISP_TEST_PROFILE", None)
    with tempfile.TemporaryFile() as counters:
        fd = counters.fileno()
        if profile:
            env["DISP_ELF_PROFILE"] = "1"
            cmd = ["bash", "-c", 'exec "$@" 3>&' + str(fd), "profile", *cmd]
        t0 = time.monotonic_ns()
        result = subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, timeout=360,
                                pass_fds=(fd,) if profile else ())
        elapsed = time.monotonic_ns() - t0
        require(result.returncode == 0, f"{args} exited {result.returncode}: {result.stderr[-1024:]!r}")
        report = {"ns": elapsed, "output": [digest(result.stdout), digest(result.stderr)]}
        if profile:
            counters.seek(0)
            data = counters.read()
            views = names()
            require(len(data) == WORD.size * (len(views) + 1), "incomplete profile")
            header, *rows = WORD.iter_unpack(data)
            report.update(sweeps=header[0], copies=header[1], peak_live=header[2],
                          hits=header[3], views=dict(zip(views, rows)))
        return report


def passes(pairs):
    if len(pairs) != PAIRS or any(a <= 0 or b <= 0 for a, b in pairs):
        return False
    ratios = [b / a for a, b in pairs]
    return median(ratios) <= 1 - MARGIN and sum(r < 1 for r in ratios) >= PAIRS - 1


def compare(old, new, workload, slot, observations):
    original = run(old, workload, True)
    candidate = run(new, workload, True)
    require(original["output"] == candidate["output"], "profile output mismatch")
    name = names()[slot]
    calls = original["views"][name][0]
    pairs = []
    observations.append({"workload": workload, "before": original, "after": candidate, "pairs": pairs})
    require(calls > 0 and not original["views"][name][3] and not candidate["views"][name][3]
            and candidate["views"][name][0] < calls and candidate["hits"] > 0,
            f"no measured reuse of {name} on {workload}")
    for i in range(PAIRS):
        order = [new, old] if i % 2 else [old, new]
        timed = {exe: run(exe, workload) for exe in order}
        require(all(r["output"] == original["output"] for r in timed.values()), "benchmark output mismatch")
        pairs.append([timed[old]["ns"], timed[new]["ns"]])
    print(workload, "paired times (ns)", pairs, flush=True)


def load(store, key):
    require(re.fullmatch("[a-f0-9]{64}", key), "invalid generation id")
    directory = store / key
    data = (directory / "manifest.json").read_bytes()
    require(digest(data) == key, "manifest hash mismatch")
    manifest = json.loads(data)
    require(manifest["abi"] == ABI, "incompatible ABI")
    require(digest((directory / "disp").read_bytes()) == manifest["binary"], "compiler hash mismatch")
    if "experiment" in manifest:
        require(digest((directory / "experiment.json").read_bytes()) == manifest["experiment"], "experiment hash mismatch")
    return manifest, directory / "disp"


def publish(store, exe, manifest, experiment=None):
    manifest = dict(manifest, binary=digest(exe.read_bytes()), abi=ABI, cpu=target_cpu())
    if experiment:
        manifest["experiment"] = digest(canonical(experiment))
    data = canonical(manifest)
    key = digest(data)
    if not (store / key).exists():
        with tempfile.TemporaryDirectory(dir=store) as tmp:
            directory = Path(tmp) / "generation"
            directory.mkdir()
            shutil.copyfile(exe, directory / "disp")
            (directory / "disp").chmod(0o555)
            (directory / "manifest.json").write_bytes(data)
            if experiment:
                (directory / "experiment.json").write_bytes(canonical(experiment))
            directory.rename(store / key)
    load(store, key)
    return key


def activate(store, key):
    load(store, key)
    with tempfile.TemporaryDirectory(dir=store) as tmp:
        link = Path(tmp) / "active"
        link.symlink_to(key)
        link.replace(store / "active")


def rejected(store, parent, name):
    return store / "rejected" / parent / (name + ".json")


def record_rejection(store, report, reason):
    path = rejected(store, report["parent"], report["proposal"])
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=store) as tmp:
        file = Path(tmp) / "experiment.json"
        file.write_bytes(canonical(dict(report, reason=reason)))
        file.replace(path)


def search(store, base, initial, expected_uses, report):
    active = store / "active"
    if active.is_symlink():
        parent = os.readlink(active)
    else:
        require(base is not None, "supply --compiler for the first generation")
        parent = publish(store, base, {"parent": None, "inputs": initial, "memo": []})
        activate(store, parent)
    current, old = load(store, parent)
    require(current["inputs"] == initial, "source changed, use a new store")
    require(current["cpu"] == target_cpu(), "CPU changed, use a new store")
    started = time.monotonic_ns()
    training = run(old, TRAIN, True)
    views = names()
    before = old.read_bytes()
    _, rows = descriptors(before, len(views))
    options = [nm for nm, row in zip(views, rows) if row[3] & 0xffff == 1
               and training["views"][nm][0] and not training["views"][nm][3]
               and not rejected(store, parent, nm).exists()]
    require(options, "no eligible profiled view")
    name = max(options, key=lambda n: training["views"][n][1])
    report.update(parent=parent, proposal=name, train=training, training_input=TRAIN,
                  pairs=PAIRS, margin=MARGIN, expected_uses=expected_uses, heldout=[])
    memo = [*current["memo"], name]
    print("Proposing reuse for", name, training["views"][name], flush=True)
    with tempfile.TemporaryDirectory(dir=store) as tmp:
        new = Path(tmp) / "candidate"
        replay = Path(tmp) / "replay"
        args = ["self-build", *["--memoize=" + v for v in memo], "-o"]
        report["build"] = run(old, [*args, new])
        evidence = report["audit"] = audit(before, new.read_bytes(), views, name)
        report["replay"] = run(new, [*args, replay])
        require(new.read_bytes() == replay.read_bytes(), "successor failed to reproduce itself")
        reference = run(old, CHECK)
        checked = report["checks"] = run(new, CHECK)
        require(reference["output"] == checked["output"], "core proof output changed")
        results = report["heldout"]
        for work in HELD_OUT:
            compare(old, new, work, evidence["slot"], results)
        cost = time.monotonic_ns() - started
        savings = sum(median(a-b for a, b in r["pairs"]) for r in results)
        report.update(search_ns=cost, savings_ns=savings)
        require(inputs() == initial, "source changed during evaluation")
        require(all(passes(r["pairs"]) for r in results) and savings * expected_uses > cost,
                "inconclusive or uneconomic gain")
        key = publish(store, new, {"inputs": initial, "memo": memo, "parent": parent}, report)
        activate(store, key)
        print("Activated", key, "from", parent, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--store", type=Path, required=True)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--expected-uses", type=int, default=1000,
                        help="expected repetitions of the complete held-out workload")
    parser.add_argument("--rollback", action="store_true")
    args = parser.parse_args()
    store = args.store.resolve()
    store.mkdir(parents=True, exist_ok=True)
    with (store / "lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        if args.rollback:
            manifest, _ = load(store, os.readlink(store / "active"))
            require(manifest["parent"], "already at the initial generation")
            activate(store, manifest["parent"])
            print("Restored", manifest["parent"])
        else:
            require(args.expected_uses > 0, "expected uses must be positive")
            report = {}
            try:
                search(store, args.compiler, inputs(), args.expected_uses, report)
            except ValueError as failure:
                if report:
                    record_rejection(store, report, str(failure))
                raise


if __name__ == "__main__":
    try:
        main()
    except (ValueError, OSError, subprocess.TimeoutExpired) as failure:
        raise SystemExit(f"Generation rejected: {failure}")
