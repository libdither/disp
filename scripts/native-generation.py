#!/usr/bin/env python
"""Linux IO and publication boundary for the native Disp experiment driver.

Disp requests individual actions and selects the winner. The host independently
checks the staged binary, measurements and source snapshot before publication.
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
import sys
import time

ROOT = Path(__file__).resolve().parents[1]
DRIVER = "scripts/native-generation.disp"
BUILDER = "scripts/native-view.disp"
TRAIN = ("lint", "lib/frontend")
HELD_OUT = [("lint", "lib/tools"), ("lint", "lib/flywheel")]
CHECK = ("test", "core/kernel.test.disp", "core/power_kernels.test.disp")
PAIRS = 5
MARGIN_PCT = 5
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
    paths += [ROOT / "core/kernel.lock.json", ROOT / "core/power_kernels.lock.json",
              Path(__file__).resolve(), ROOT / DRIVER, ROOT / BUILDER]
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


def audit_code(before, after, views, name, reference, checked, receipt):
    """The checked body and its unused tail must be the only changes to the ELF."""
    table, rows = descriptors(before, len(views))
    slot = views.index(name)
    root, va, tc, flags = rows[slot]
    start = va - 0x400000
    require(before[120] == 0xe9, "missing jump over embedded code")
    code_end = 125 + struct.unpack_from("<I", before, 121)[0]
    end = rows[slot + 1][1] - 0x400000 if slot + 1 < len(rows) else code_end
    require(start < end <= code_end < table and before[start:end] == reference,
            "reference bytes do not match the incumbent")
    require(receipt == f"verified {name} {flags & 255} {flags >> 16}", "wrong view evidence")
    require(0 < len(checked) <= len(reference), "invalid replacement length")
    padded = checked.ljust(len(reference), b"\xcc")
    require(padded != reference and before[:start] + padded + before[end:] == after,
            "unexpected change outside the checked implementation")
    return {"descriptor": table + slot * WORD.size, "slot": slot, "name": name,
            "root": root, "code_address": va, "constants": tc, "flags": flags,
            "reference": digest(reference), "checked": digest(checked), "length": len(checked),
            "receipt": receipt}


def run(exe, args, profile=False, *, receipts=None):
    cmd = [str(exe), *map(str, args)]
    env = dict(os.environ, DISP_ROOT=str(ROOT))
    env.pop("DISP_ELF_PROFILE", None)
    env.pop("DISP_ELF_GC_THRESHOLD", None)
    env.pop("DISP_TRIAL", None)
    with tempfile.TemporaryFile() as counters:
        fd = counters.fileno()
        if profile:
            env["DISP_ELF_PROFILE"] = "1"
            cmd = ["bash", "-c", 'exec "$@" 3>&' + str(fd), "profile", *cmd]
        t0 = time.monotonic_ns()
        result = subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, timeout=1200 if receipts is not None else 360,
                                pass_fds=(fd,) if profile else ())
        elapsed = time.monotonic_ns() - t0
        require(result.returncode == 0, f"{args} exited {result.returncode}: {result.stderr[-1024:]!r}")
        report = {"ns": elapsed, "output": [digest(result.stdout), digest(result.stderr)]}
        if receipts is not None:
            lines = result.stdout.decode().splitlines()
            receipts.extend(line for line in lines if re.fullmatch(r"verified \w+ [0-9]+ [0-9]+", line))
            report["proposals"] = [line for line in lines if re.fullmatch(r"proposal \w+ [\w+-]+", line)]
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
    return (sum(100 * b <= (100 - MARGIN_PCT) * a for a, b in pairs) > PAIRS // 2 and
            sum(b < a for a, b in pairs) >= PAIRS - 1)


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
    path = rejected(store, report["parent"], policy_key(report["kind"], report["proposal"]))
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=store) as tmp:
        file = Path(tmp) / "experiment.json"
        file.write_bytes(canonical(dict(report, reason=reason)))
        file.replace(path)


def policy_key(kind, name):
    return name if kind == "memo" else "x86-" + name


def measure_pair(old, new, item, first):
    require(first == ("old" if len(item["pairs"]) % 2 == 0 else "new"), "nonalternating pair")
    order = [old, new] if first == "old" else [new, old]
    timed = {exe: run(exe, item["workload"]) for exe in order}
    require(all(r["output"] == item["before"]["output"] for r in timed.values()), "benchmark output mismatch")
    pair = [timed[old]["ns"], timed[new]["ns"]]
    item["pairs"].append(pair)
    return " ".join(map(str, pair))


def build(exe, out, memo, code):
    flags = ["--memoize=" + name for name in memo] + ["--x86=" + name for name in code]
    args = ["self-build", *flags, "-o", out]
    if not code:
        return run(exe, args)
    receipts = []
    result = run(exe, args, receipts=receipts)
    for field, evidence in (("receipts", receipts), ("proposals", result["proposals"])):
        require(sorted(s.split()[1] for s in evidence) == sorted(code),
                f"missing compiler evidence ({field}) for {code}, got {evidence}")
    return dict(result, receipts=receipts)


def io_request(directory, report, op, *args):
    """Execute a single IO request from scripts/native-generation.disp."""
    store = directory.parent
    parent = report["parent"]
    current, old = load(store, parent)
    new = directory / "candidate"
    views = names()
    if op == "train":
        require(args == TRAIN[1:], "invalid training input")
        training = report["train"] = run(old, TRAIN, True)
        _, rows = descriptors(old.read_bytes(), len(views))
        result = []
        for nm, row in zip(views, rows):
            calls, cycles, _, traps = training["views"][nm]
            cache = row[3] & 256 or rejected(store, parent, nm).exists()
            code = nm in current["code"] or rejected(store, parent, policy_key("x86", nm)).exists()
            result.append(f"{nm} {row[3] & 255} {calls} {cycles} {traps} "
                          f"{'busy' if cache else 'free'} {'busy' if code else 'free'}")
        return "\n".join(result)
    if op == "build":
        kind, name = args
        require(kind in ("memo", "x86") and name in views, "unknown policy")
        require(not rejected(store, parent, policy_key(kind, name)).exists(), "already rejected")
        calls, _, _, traps = report["train"]["views"][name]
        field = "memo" if kind == "memo" else "code"
        require(calls and not traps and name not in current[field], "ineligible proposal")
        report.update(kind=kind, proposal=name, memo=current["memo"].copy(), code=current["code"].copy())
        report[field].append(name)
        result = report["build"] = build(old, new, report["memo"], report["code"])
        before, after = old.read_bytes(), new.read_bytes()
        if kind == "memo":
            evidence = audit(before, after, views, name)
        else:
            evidence = audit_code(before, after, views, name,
                                  (directory / ("candidate.raw." + name)).read_bytes(),
                                  (directory / ("candidate.checked." + name)).read_bytes(),
                                  next((s for s in result["receipts"] if s.split()[1] == name), ""))
        report.update(audit=evidence, binary=digest(after))
        return ""
    require(digest(new.read_bytes()) == report["binary"], "candidate changed")
    if op == "replay":
        replay = directory / "replay"
        report["replay"] = build(new, replay, report["memo"], report["code"])
        require(new.read_bytes() == replay.read_bytes() and
                all(report["replay"].get(k) == report["build"].get(k)
                    for k in ("receipts", "proposals")), "failed replay")
    elif op == "check":
        reference = run(old, CHECK)
        report["checks"] = run(new, CHECK)
        require(reference["output"] == report["checks"]["output"], "core proof output changed")
    elif op == "profile":
        work = ("lint", args[0])
        require(work in HELD_OUT, "invalid held-out input")
        a, b = run(old, work, True), run(new, work, True)
        report["heldout"].append({"workload": work, "before": a, "after": b, "pairs": []})
        require(a["output"] == b["output"], "profile output mismatch")
        name = report["proposal"]
        left, right = a["views"][name], b["views"][name]
        require(left[0] and not left[3] and not right[3], "unexercised or trapped view")
        if report["kind"] == "memo":
            require(right[0] < left[0] and b["hits"], f"no measured reuse of {name} on {work}")
        else:
            require(right[0] > 0, "replacement did not run")
    elif op == "pair":
        item = report["heldout"][-1]
        require(args[0] == item["workload"][1], "wrong timing input")
        return measure_pair(old, new, item, args[1])
    elif op == "cost":
        return str(time.monotonic_ns() - report["started"])
    else:
        raise ValueError("unknown host request")
    return ""


def validate(report):
    results = report["heldout"]
    require("failure" not in report, report.get("failure"))
    require(all(k in report for k in ("build", "audit", "replay", "checks")), "incomplete evidence")
    require([tuple(r["workload"]) for r in results] == HELD_OUT, "incomplete held-out results")
    require(all(passes(r["pairs"]) for r in results), "inconclusive gain")
    savings = sum(median(a - b for a, b in r["pairs"]) for r in results)
    report.update(savings_ns=savings)
    require(savings * report["expected_uses"] > report["search_ns"], "uneconomic gain")


def search(store, base, initial, expected_uses, strategy):
    active = store / "active"
    if active.is_symlink():
        parent = os.readlink(active)
    else:
        require(base is not None, "supply --compiler for the first generation")
        parent = publish(store, base, {"parent": None, "inputs": initial, "memo": [], "code": []})
        activate(store, parent)
    current, old = load(store, parent)
    require(current["inputs"] == initial, "source changed, use a new store")
    require(current["cpu"] == target_cpu(), "CPU changed, use a new store")
    with tempfile.TemporaryDirectory(dir=store) as tmp:
        directory = Path(tmp)
        state = directory / "experiment.json"
        state.write_bytes(canonical(dict(parent=parent, started=time.monotonic_ns(), training_input=TRAIN,
                                        pairs=PAIRS, margin=MARGIN_PCT / 100, expected_uses=expected_uses,
                                        strategy=strategy, heldout=[])))
        cmd = [old, "run", "--raw", DRIVER, sys.executable, strategy, str(expected_uses)]
        result = subprocess.run(cmd, cwd=ROOT, env=dict(os.environ, DISP_TRIAL=tmp, DISP_ROOT=str(ROOT)),
                                capture_output=True, text=True)
        report = json.loads(state.read_bytes())
        report["search_ns"] = time.monotonic_ns() - report.pop("started")
        for item in report["heldout"]:
            print(item["workload"], "paired times (ns)", item["pairs"])
        print(result.stdout, end="")
        try:
            require(result.returncode == 0 and result.stdout.splitlines()[-1:] == ["promote"],
                    report.get("failure") or result.stderr.strip() or "driver declined promotion")
            validate(report)
            new = directory / "candidate"
            require(digest(new.read_bytes()) == report["binary"], "candidate changed")
            require(inputs() == initial, "source changed during evaluation")
            key = publish(store, new, {"inputs": initial, "memo": report["memo"], "code": report["code"],
                                       "parent": parent}, report)
            activate(store, key)
            print("Activated", key, "from", parent)
        except ValueError as failure:
            if "proposal" in report:
                record_rejection(store, report, str(failure))
            raise


def main():
    if sys.argv[1:2] == ["--io"]:
        directory = Path(os.environ["DISP_TRIAL"])
        state = directory / "experiment.json"
        report = json.loads(state.read_bytes())
        try:
            reply = io_request(directory, report, *sys.argv[2:])
        except (ValueError, OSError, subprocess.TimeoutExpired) as failure:
            report["failure"] = str(failure)
            raise
        finally:
            state.write_bytes(canonical(report))
        print(reply, end="")
        return
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--store", type=Path, required=True)
    parser.add_argument("--compiler", type=Path)
    parser.add_argument("--expected-uses", type=int, default=1000,
                        help="expected repetitions of the complete held-out workload")
    parser.add_argument("--strategy", choices=("auto", "memo", "x86"), default="auto")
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
            require(0 < args.expected_uses <= 1_000_000, "expected uses must be between 1 and 1000000")
            search(store, args.compiler, inputs(), args.expected_uses, args.strategy)


if __name__ == "__main__":
    try:
        main()
    except (ValueError, OSError, subprocess.TimeoutExpired) as failure:
        raise SystemExit(f"Generation rejected: {failure}")
