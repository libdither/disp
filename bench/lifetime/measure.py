"""Run a sealed experiment. One immutable image and one current job cross each process boundary."""

import argparse
import gzip
import hashlib
import json
import resource
import subprocess
import tempfile
from pathlib import Path
from random import Random
from time import monotonic_ns

from episodes import IMAGES, development, exam, interaction

HERE = Path(__file__).resolve().parent
BASE = ("lifetime", "agent", "fusion", "work", "run")
IMAGE = "89d5a1845625b298375c41b70323906fc38ab053084783885dbbd640c204ffa4"
METHODS = tuple(IMAGES)
NATIVE_REPEATS = 6
LIMIT = {"load": 16, "solve": 16, "check": 12, "run": 16, "store": 16, "reopen": 16}
ROLES = ("proposal", "prediction", "schedule", "generator", "updater")
DEADLINE = {"native": 30, "reference": 900}
ACTIONS = ("left", "right", "source", "sample")
CAP = 96


def require(condition, detail):
    if not condition:
        raise ValueError(detail)


def sha(data):
    return hashlib.sha256(data).hexdigest()


def dump(v):
    return (json.dumps(v, sort_keys=True, separators=(",", ":")) + "\n").encode()


def write(path, data):
    path.parent.mkdir(exist_ok=True, parents=True)
    raw = dump(data)
    with path.open("xb") as f:
        f.write(gzip.compress(raw, mtime=0) if path.suffix == ".gz" else raw)


def read(path):
    raw = path.read_bytes()
    return json.loads(gzip.decompress(raw) if path.suffix == ".gz" else raw)


def describe(job):
    return {
        "phase": job.phase,
        "key": job.key,
        "flipped": job.flip,
        "forecast": job.hot,
        "practice": job.training,
        "depth": job.depth,
        "sizes": list(job.sizes),
        "public": sha(job.public),
        "private": sha(job.private),
    }


def plan():
    episodes = exam()
    recordings = {key: list(map(describe, js)) for key, js in episodes.items()}
    # Practice has only leaf tests at depth zero or one. Tests open a stem at unseen depths.
    all_jobs = [j for js in episodes.values() for j in js]
    require(all(j.depth <= 1 if j.training else j.depth >= 3 for j in all_jobs), "mixed depth split")
    require(
        not ({j.packet for j in development() + interaction()} & {j.packet for j in all_jobs}),
        "overlapping jobs",
    )
    inputs = [f"{name}.disp" for name in BASE] + ["episodes.py", "measure.py"]
    return {
        "sources": {name: sha((HERE / name).read_bytes()) for name in inputs},
        "episodes": recordings,
        "interaction": list(map(describe, interaction())),
        "methods": {k: v.hex() for k, v in IMAGES.items()},
        "repeats": NATIVE_REPEATS,
        "bits": LIMIT,
        "bytes": CAP,
        "deadline": DEADLINE,
        "uses": 32,
        "metric": "sum of reference steps across all four episodes, unit weights, invalid is infinity",
    }


def check_executable(exe):
    protocol = read(HERE / "protocol.json")
    require(protocol == plan(), "changed experiment")
    require(sha(exe.read_bytes()) == IMAGE, "different checked executable")
    return {"protocol": sha(dump(protocol)), "binary": IMAGE}


def parse(command, raw, before, job):
    header, newline, state = raw.partition(b"\n")
    require(newline and state and len(state) <= CAP and max(state) <= 2, "invalid state framing")
    fields = header.decode("ascii").split()
    action = fields.pop()
    require(action in ACTIONS, header.decode("ascii"))
    data = {"action": action, "state": state.hex()}
    if command == "native":
        require(not fields, "expected only the actual action")
        return data
    labels = ["load", "solve", "check"] + ["run"] * len(job.sizes) + ["store"]
    if state != before:
        labels.append("reopen")
    expected = labels + ["total", "start", "end"]
    tokens = [item.split("=") for item in fields]
    require([item[0] for item in tokens] == expected, "incomplete receipt")
    require(all(len(row) == 2 and row[1].isdigit() for row in tokens), "invalid timing")
    values = [int(v) for _, v in tokens]
    costs, (total, start, end) = values[:-3], values[-3:]
    require(start == len(before) and end == len(state), "inconsistent size")
    require(sum(costs) == total and 0 < len(job.sizes) <= 32, "wrong bill")
    for key, n in zip(labels, costs, strict=True):
        require(0 < n <= 1 << LIMIT[key], "outside budget")
    return {**data, "steps": costs}


def invoke(exe, mode, cwd, job, before):
    argv = [exe, "--native"] if mode == "native" else [exe]
    # Host timing covers IPC, transport parsing, all candidate work, checking, execution and output.
    payload = job.packet + before
    start = monotonic_ns()
    p = subprocess.run(
        argv, input=payload, cwd=cwd, env={}, capture_output=True, check=False, timeout=DEADLINE[mode]
    )
    elapsed = monotonic_ns() - start
    require(p.returncode == 0 and not p.stderr, (p.returncode, p.stderr[-300:]))
    result = parse(mode, p.stdout, before, job)
    require(0 < elapsed <= DEADLINE[mode] * 10**9, "deadline")
    return {**result, "command_ns": elapsed}


def lane(exe, path, mode, episodes, states, rep=0):
    machine = check_executable(exe)
    began = monotonic_ns()
    result = {}
    total = 0
    journal = path.with_suffix(".partial")
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp, journal.open("xb") as progress:
        for key, jobs in episodes.items():
            images = states.copy()
            rows = []
            for i, job in enumerate(jobs):
                order = list(images)
                Random(f"pair/{rep // 2}/{key}/{i}").shuffle(order)
                if rep % 2:
                    order.reverse()
                items = {}
                for k in order:
                    r = items[k] = invoke(exe, mode, tmp, job, images[k])
                    total += r["command_ns"]
                    images[k] = bytes.fromhex(r["state"])
                progress.write(dump([key, i, order, items]))
                progress.flush()
                rows.append([order, items])
                print(path.name, key, i + 1, len(jobs), round(total / 1e9, 3), flush=True)
            result[key] = rows
        require(not list(Path(tmp).iterdir()), "undeclared file")
    elapsed = monotonic_ns() - began
    require(machine == check_executable(exe) and elapsed >= total, "changed binary or source")
    record = {
        "machine": machine,
        "mode": mode,
        "repeat": rep,
        "streams": result,
        "start": {k: v.hex() for k, v in states.items()},
        "commands_ns": total,
        "harness_ns": elapsed - total,
        "max_rss_kib": resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss,
    }
    write(path, record)
    journal.unlink()
    return record


def split_image(data):
    # The context has one structural hole for each of the five trees. Retain their exact bytes.
    result = []
    for i in range(len(ROLES)):
        if i < len(ROLES) - 1:
            require(data.startswith(b"\x02"), "invalid program")
            data = data[1:]
        n, need = 0, 1
        while need:
            need += data[n] - 1
            n += 1
        result.append(data[:n])
        data = data[n:]
    require(not data, "trailing bytes")
    return result


def plug(base, other, indices):
    xs, ys = split_image(base), split_image(other)
    for i in indices:
        xs[i] = ys[i]
    return b"".join([b"\x02" + x for x in xs[:-1]] + [xs[-1]])


def interventions(anchor):
    jobs = exam()["change"]
    rows = anchor["streams"]["change"]
    p = IMAGES["agent"]
    q = bytes.fromhex(rows[0][1]["agent"]["state"])
    variants = {
        "incumbent": p,
        "proposal": plug(p, q, [0]),
        "prediction": plug(p, q, [1]),
        "joint": plug(p, q, [0, 1]),
    }
    yield "interaction", {"interaction": interaction()}, variants
    before = p
    for i, (_, items) in enumerate(rows):
        after = bytes.fromhex(items["agent"]["state"])
        if before != after:
            patches = {"undo": before}
            for j, name in enumerate(ROLES):
                trial = plug(after, before, [j])
                if trial != after and trial not in patches.values():
                    patches[name] = trial
            yield f"after-{i}", {"change": jobs[i + 1 :]}, patches
        before = after


def run(args):
    exe = args.executable.resolve()
    work = args.work
    if args.command == "probe":
        with tempfile.TemporaryDirectory() as tmp:
            for mode in DEADLINE:
                image = IMAGES["agent"]
                for job in development():
                    row = invoke(exe, mode, tmp, job, image)
                    print(mode, row)
                    image = bytes.fromhex(row["state"])
        return
    check_executable(exe)
    jobs = exam()
    if args.command == "native":
        for i in range(NATIVE_REPEATS):
            lane(exe, work / f"native-{i}.json", "native", jobs, IMAGES, i)
    elif args.command == "intervene":
        for name, streams, starts in interventions(read(work / "agent.json")):
            lane(exe, work / f"{name}.json", "reference", streams, starts)
    elif args.command == "repeat":
        lane(exe, work / "repeat.json", "reference", jobs, {"agent": IMAGES["agent"]})
    else:
        index, count = map(int, args.part.split("/"))
        require(0 <= index < count <= len(METHODS), "invalid shard")
        for key in METHODS[index::count]:
            dest = work / f"{key}.json"
            require(not dest.exists(), "use a fresh results directory")
            lane(exe, dest, "reference", jobs, {key: IMAGES[key]})


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", choices=("probe", "reference", "native", "intervene", "repeat"))
    parser.add_argument("executable", type=Path)
    parser.add_argument("work", type=Path)
    parser.add_argument("--part", default="0/1", help="zero-based index/count of reference methods")
    run(parser.parse_args())
