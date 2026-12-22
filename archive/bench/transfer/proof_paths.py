"""Fit a proof method separately from the equation and replay it in fresh processes."""

import argparse
import hashlib
import os
import shutil
import subprocess
from itertools import permutations
from pathlib import Path
from statistics import median

import chain_trials
import codecs_study
import forward_trials as forward
import frozen
import replication
import study
import witness
from study import HERE, ROOT, digest, fields, read, require, save
from trees import encode

COMPILER = "f20826c1862c9daab915029ce2879c21900ff47f9f20095eaaf030083b5800f9"
LEDGER = "e86e78dd591775a49de06f679f153677dbe54a5fdc3eac56ad5f6a7a4a06830a"
GUIDE = "47c585c5ef3a961170c0744ddbe66ebfdcc048c2b70c2ee4f76a999c328d9808"
INPUTS = "9702179155fc0b1e5ab4ee9cd108f60f50f5a9d42cd80dfc1016c21e66c373f9"
MODES = ("cases", "full", "split", "fallback", "portfolio")


def subjects():
    text = "".join(q.name + " " + digest(q) + "\n" for q in sorted((HERE / "paths").glob("*")) if q.is_file())
    require(hashlib.sha256(text.encode()).hexdigest() == INPUTS, "changed proof transfer subjects")
    return study.load_suite("paths")


def command(compiler, mode, store):
    return [
        compiler,
        "opt",
        "--recursive",
        "--derive",
        "--fuel=1",
        "--proof-strategy=" + mode,
        "--state-dir=" + str(store),
    ]


def run(compiler, mode, store, name, output=None):
    args = command(compiler, mode, store) + [f"--target=bench/transfer/paths/{name}.disp:{name}"]
    if output is not None:
        args.append("--out=" + str(output))
    lines, dt = codecs_study.invoke(args)
    stats = fields(lines[-1])
    require(stats["state"] == LEDGER and (store / "equations").read_text() == LEDGER, "different equations")
    require(all(s.startswith("choices ") for s in lines[:-1]), f"bad output {lines[:2]}")
    if mode == "cases":
        require(stats["proof_state"] == GUIDE, "different proof strategy")
    stats.update(elapsed_ns=dt, choices=lines[:-1])
    if output is not None:
        stats["elf"] = digest(output)
    print(
        name,
        mode,
        stats["law"],
        stats["proof_method"],
        stats["proof_ops"],
        round(dt / 1e9, 3),
        *lines[:-1],
        flush=True,
    )
    return stats


def examples(subject):
    for args, value in [*subject.checks, *((a, v) for _, a, v in subject.workloads)]:
        yield b"".join(map(encode, args)), encode(value)


def build(folder, compiler, state):
    require(digest(compiler) == COMPILER, "different optimizer")
    require((state / ("branches-" + LEDGER)).read_text() == GUIDE, "different strategy")
    for i, subject in enumerate(subjects()):
        seen = set()
        for mode in MODES[i % 5 :] + MODES[: i % 5]:
            dest = folder / subject.name / mode
            out = dest / "run"
            receipt = dest / "build.json"
            if receipt.exists():
                stats = read(receipt)
                require(digest(out) == stats["elf"], "changed executable")
            else:
                dest.mkdir(parents=True)
                store = shutil.copytree(state, dest / "state")
                stats = run(compiler, mode, store, subject.name, out)
                save(receipt, stats)
            if stats["elf"] not in seen:
                for payload, expected in examples(subject):
                    for native in (False, True):
                        study.execute(out, payload, expected, native)
                seen.add(stats["elf"])


PATCH = HERE / "case-proof.patch"
SOURCE = "7a63945754991db669a4d9a5d37ed23bbdb889e6fc6d0b19386a344866d8cc0b"
ARCHIVE = HERE / "results/proof-paths.json.gz"
STUDY = ("reminders", "calendar", "registry")
POINTER = "branches-" + LEDGER
LIMIT = 2**64 - 1
ORDERS = tuple(permutations(("cases", "portfolio", "fallback")))
IDENTITY = (
    "program",
    "feature",
    "graph",
    "law",
    "attempts",
    "sites",
    "rank",
    "proof_state",
    "proof_ops",
    "proof_method",
    "fallbacks",
    "valid",
    "refused",
    "state",
    "choices",
)


def tools(root, lean):
    require(digest(PATCH) == SOURCE, "changed case study")
    src = root / "source"
    frozen.compiler_source(src, "forward")
    subprocess.run(["git", "apply", PATCH], check=True, cwd=src)
    compiler = witness.pack(src, lean, src / "optimizer")
    require(digest(compiler) == COMPILER, "changed proof pilot")
    return compiler


def ledger(reference):
    learned = forward.dual.histories(reference["training"], forward.REVISION, "f")["learned"]
    require(learned[0]["active"]["equations"] == LEDGER, "changed training ledger")
    return learned[1]


def selector_id(payload):
    return hashlib.sha256(b"case-split-v1:" + payload).hexdigest()


def fit(folder, compiler, reference):
    state = folder / "state"
    state.mkdir()
    for key, value in ledger(reference).items():
        (state / key).write_bytes(value)
    args = command(compiler, "learn-cases", state)
    for i, name in enumerate(STUDY):
        phase = "train" if i == 0 else "validation"
        args.append(f"--{phase}-target=bench/transfer/dual/{name}.disp:{name}")
    log, dt = codecs_study.invoke(args)
    save_fit(folder, state, log, dt)


def save_fit(folder, state, log, dt):
    require(
        (state / POINTER).read_text() == GUIDE and log[-1] == "proof_state=" + GUIDE,
        "different training result",
    )
    save(folder / "training.json", {"guide": (state / GUIDE).read_text(), "log": log, "elapsed_ns": dt})


def store_bytes(folder):
    return {p.name: p.read_bytes() for p in folder.iterdir()}


def repeat(folder, compiler, cpu):
    require(digest(compiler) == COMPILER, "wrong proof executable")
    os.sched_setaffinity(0, {cpu})
    cases = subjects()
    save(folder / "core.json", cpu)
    for index, order in enumerate(ORDERS):
        for i, subject in enumerate(cases):
            steps = []
            plans = ORDERS[(index + i) % len(ORDERS)]
            for mode in plans:
                dest = folder / subject.name / mode
                baseline = read(dest / "build.json")
                stats = run(compiler, mode, dest / "state", subject.name)
                require(all(stats[k] == baseline[k] for k in IDENTITY), "changed solve")
                steps.append(stats)
            save(folder / subject.name / f"round-{index}.json", steps)


def negative(folder, compiler, state):
    require(digest(compiler) == COMPILER, "wrong pilot")
    folder.mkdir(parents=True)
    original = (state / GUIDE).read_bytes()
    lines = original.splitlines(keepends=True)
    # Let the outer content hash pass for the inner structural checks.
    tests = {
        "missing": (None, "invalid object id"),
        "damaged": (original + b"!", "corrupt object"),
        "unbound": (b"f" * 64 + b"\n" + b"".join(lines[1:]), "invalid proof selector"),
        "untrained": (lines[0] + b"".join(lines[3:]), "invalid proof selector"),
        "unvalidated": (b"".join(lines[:3]), "invalid proof selector"),
        "disagrees": (original.replace(b" f000101011 split", b" f000101011 full"), "invalid proof selector"),
        **{name: (original, "reused proof-training program") for name in STUDY},
        "alias": (original, "reused proof-training program"),
    }
    src = (HERE / "dual/reminders.disp").read_text()
    alias = folder / "alias.disp"
    alias.write_text(src.replace("../../../lib/", str(ROOT) + "/lib/").replace("reminders :", "renamed :"))
    checks = {}
    for tag, (raw, error) in tests.items():
        store = shutil.copytree(state, folder / tag)
        if raw is None:
            (store / POINTER).unlink()
        else:
            token = GUIDE if tag == "damaged" else selector_id(raw)
            (store / token).write_bytes(raw)
            (store / POINTER).write_text(token)
        target = witness.spec(tag, "dual") if tag in STUDY else witness.spec("interrupts", "paths")
        if tag == "alias":
            target = str(alias) + ":renamed"
        output = store / "unexpected"
        before = store_bytes(store)
        witness.run([*command(compiler, "cases", store), "--target=" + target, "--out=" + str(output)], error)
        require(not output.exists() and store_bytes(store) == before, "failure changed state")
        checks[tag] = error
    save(folder / "negative.json", checks)


def validate_history(training, reference):
    log = training["log"]
    require(len(log) == 6 and log[-1] == "proof_state=" + GUIDE, "missing selector discovery")
    guide = training["guide"]
    require(selector_id(guide.encode()) == GUIDE, "different selector")
    rows = guide.splitlines()
    require(rows[0] == LEDGER and len(rows) == 6, "wrong proof ledger")
    labels = [s.split() for s in rows[1:]]
    for i, name in enumerate(STUDY):
        graph = reference["replayed"]["dual"][name]["learned"]["program"]
        prefix = "train" if i == 0 else "validate"
        r = fields(log[i + 2])
        require(
            log[i + 2].split()[:2] == [prefix, graph] and r["valid"] == "2" and r["refused"] == "0",
            "different proof examples",
        )
        methods = r["proof_method"].split(",")
        expected = [row[-1] for row in labels if row[:2] == [prefix, graph]]
        require(len(expected) == (2 if i < 2 else 1) and set(expected) <= set(methods), "missing validation")
    costs = [choice(line) for line in log[:2]]
    for row, (feat, full, split, winner) in zip(labels[:2], costs, strict=True):
        require(row[2:] == [feat, winner] and max(full, split) == LIMIT, "different proof contest")
    require(
        sum(min(a, b) for _, a, b, _ in costs) == int(fields(log[2])["proof_ops"]), "incorrect proof size"
    )
    require(training["elapsed_ns"] >= sum(int(fields(line)["proof_ns"]) for line in log[2:5]), "bad fit time")
    return {row[1] for row in labels}, {row[2]: row[3] for row in labels[:2]}


def choice(line):
    tag, feat, a, b, method = line.split()
    x, y = int(a), int(b)
    require(0 < x <= LIMIT and 0 < y <= LIMIT and tag == "choices", "invalid proof costs")
    require(len(feat) == 10 and feat[0] == "f" and set(feat[1:]) <= {"0", "1"}, "invalid proof feature")
    best = "-" if min(x, y) == LIMIT else "full" if x <= y else "split"
    require(best == method, "wrong proof winner")
    return feat, x, y, best


def times(row):
    elapsed = row["elapsed_ns"]
    prepare, search, proof, generate, check, emit = (
        int(row[k + "_ns"]) for k in ("prepare", "search", "proof", "generate", "check", "emit")
    )
    require(
        0 < prepare
        and 0 < emit
        and 0 <= generate + check <= proof <= search
        and prepare + search + emit <= elapsed
        and generate > 0
        and check >= 0,
        "invalid proof measurement",
    )


def verify_style(mode, row, portfolio, choices, labels):
    times(row)
    count = len(choices)
    require(len(labels) == 2 and len(set(labels.values())) == 2, "unidentified proof choice")
    # Each differing bit separates exactly one pair. Disp breaks ties in feature order.
    index = next(i for i in range(1, 10) if len({x[i] for x in labels}) == 2)
    table = {feature[index]: method for feature, method in labels.items()}
    methods = []
    operations = second = 0
    laws = []
    for (feature, full, split, best), law in zip(choices, portfolio["law"].split(","), strict=True):
        pick = mode
        if mode in ("cases", "learned-first"):
            pick = table[feature[index]]
        elif mode == "portfolio":
            pick = best
            second += 1
        elif mode in ("fallback", "split-first"):
            pick = "full" if mode == "fallback" else "split"
        recovery = mode in ("learned-first", "fallback", "split-first")
        if recovery and (full if pick == "full" else split) == LIMIT:
            pick = "split" if pick == "full" else "full"
            second += 1
        cost = full if pick == "full" else split
        require((min(full, split) == LIMIT) == (law == "-"), "uncertified equation")
        if cost != LIMIT:
            operations += cost
        laws.append(law if cost != LIMIT else "-")
        methods.append((cost != LIMIT, pick))
    # The native summary lists failed proof attempts before successful ones.
    valid = sum(ok for ok, _ in methods)
    require([ok for ok, _ in methods] == [law != "-" for law in laws], "inconsistent selected proof")
    methods.sort(key=lambda x: x[0])
    expected = {
        "attempts": count,
        "sites": count,
        "valid": valid,
        "refused": count - valid,
        "law": ",".join(laws),
        "proof_method": ",".join(m for _, m in methods),
        "proof_ops": operations,
        "fallbacks": second,
        "state": LEDGER,
        "rank": ",".join("1" if l != "-" else "0" for l in laws),
        "proof_state": GUIDE if mode in ("cases", "learned-first") else "-",
        "restored": 0,
    }
    require(all(row[k] == str(v) for k, v in expected.items()), "incorrect method or proof cost for " + mode)
    require(mode == "portfolio" or not row["choices"], "unexpected proof search")
    require(row["program"] == portfolio["program"] and row["feature"] == portfolio["feature"], "other goal")
    require((valid == 0) == (row["program"] == row["graph"]), "unexpected graph")
    require(
        all(
            len(row[k]) == 64 and set(row[k]) <= set("0123456789abcdef") for k in ("program", "graph", "elf")
        ),
        "wrong graph or executable",
    )
    require(
        (row["law"] == portfolio["law"])
        == (row["elf"] == portfolio["elf"])
        == (row["graph"] == portfolio["graph"]),
        "different output from the same equations",
    )


def verify_subject(subject, builds, labels):
    require(builds.keys() == set(MODES), "missing proof control")
    best, chosen = builds["portfolio"], builds["cases"]
    choices = [choice(s) for s in best["choices"]]
    require(len(choices) == (1 if subject.name == "paired_hits" else 2), "wrong goal count")
    for mode, row in builds.items():
        verify_style(mode, row, best, choices, labels)
    fresh = sum(feat not in labels for feat, _, _, _ in choices)
    solved = int(chosen["valid"])
    both = solved == 2 and chosen["elf"] == best["elf"] and chosen["proof_ops"] == best["proof_ops"]
    mixed = min(int(builds[m]["valid"]) < solved for m in ("full", "split"))
    qualifies = subject.group != "controls" and fresh > 0 and both and mixed
    return {
        "group": subject.group,
        "preferred": chosen["proof_method"],
        "valid": solved,
        "full": int(builds["full"]["valid"]),
        "split": int(builds["split"]["valid"]),
        "portfolio": int(best["valid"]),
        "optimal": chosen["proof_ops"] == best["proof_ops"] and chosen["elf"] == best["elf"],
        "fresh": fresh,
        "sites": len(choices),
        "same_law": len(set(chosen["law"].split(","))) == 1 and solved == 2,
        "qualifies": qualifies,
        "ops": int(chosen["proof_ops"]),
        "profiles": [x[0] for x in choices],
    }


def verify_times(index, builds, trials):
    require(len(trials) == len(ORDERS), "incomplete paired trials")
    pairs = []
    for i, timeseries in enumerate(trials):
        r = dict(zip(ORDERS[(i + index) % len(ORDERS)], timeseries, strict=True))
        for mode, t in r.items():
            require(all(t[k] == builds[mode][k] for k in IDENTITY) and "elf" not in t, "changed trial")
            times(t)
        pairs.append(r)
    return pairs


def differences(rounds):
    result = {}
    for mode in ("fallback", "portfolio"):
        result[mode] = {}
        for field in ("proof_ns", "search_ns", "elapsed_ns"):
            delta = [int(r[mode][field]) - int(r["cases"][field]) for r in rounds]
            result[mode][field] = {
                "won": sum(n > 0 for n in delta),
                "median_ns": median(delta),
                "net_ns": sum(delta),
            }
    return result


def check(data, reference):
    require(
        data["inputs"] == INPUTS and digest(PATCH) == SOURCE and data["compiler"] == COMPILER,
        "wrong subjects or proof optimizer",
    )
    known, labels = validate_history(data["training"], reference)
    known.update(row["program"] for row in reference["retention"]["full"].values())
    known.update(row["builds"]["learned"]["program"] for row in reference["runs"][0]["rows"].values())
    for earlier in reference["replayed"].values():
        known.update(row["learned"]["program"] for row in earlier.values())
    known.update(line.split()[1] for line in ledger(reference)[LEDGER].decode().splitlines())
    failures = dict(
        missing="invalid object id",
        damaged="corrupt object",
        **dict.fromkeys(("unbound", "untrained", "unvalidated", "disagrees"), "invalid proof selector"),
        **dict.fromkeys((*STUDY, "alias"), "reused proof-training program"),
    )
    require(data["negative"] == [failures] * 5, "negative control mismatch")
    cases = subjects()
    require(set(data["subjects"]) == {c.name for c in cases}, "wrong transfer programs")
    rows = {}
    pairs = []
    programs = outputs = 0
    for index, subject in enumerate(cases):
        entry = data["subjects"][subject.name]
        builds = entry["builds"]
        program = builds["cases"]["program"]
        require(program not in known, "program used earlier")
        known.add(program)
        detail = verify_subject(subject, builds, labels)
        trials = verify_times(index, builds, entry["times"])
        detail["timing"] = differences(trials)
        if detail["optimal"]:
            pairs.extend(trials)
        rows[subject.name] = detail
        binary_count = len({b["elf"] for b in builds.values()})
        programs += binary_count
        outputs += binary_count * 2 * (len(subject.checks) + len(subject.workloads))
    groups = {r["group"] for r in rows.values() if r["group"] != "controls"}
    qualified = [r for r in rows.values() if r["qualifies"]]
    covered = sorted(g for g in groups if all(r["qualifies"] for r in rows.values() if r["group"] == g))
    repeated = sum(r["same_law"] for r in qualified)
    return {
        "rows": rows,
        "qualifying": len(qualified),
        "groups": covered,
        "same": repeated,
        "passed": len(qualified) >= 4 and len(covered) >= 2 and repeated >= 2,
        "fit_ns": data["training"]["elapsed_ns"],
        "optimal_pairs": len(pairs),
        "costs": differences(pairs) if pairs else {},
        "programs": programs,
        "outputs": outputs,
    }


def pack(folder, reference, out):
    training = read(folder / "training.json")
    expected = {**ledger(reference), GUIDE: training["guide"].encode(), POINTER: GUIDE.encode()}
    subjects_data = {}
    for c in subjects():
        path = folder / c.name
        builds = {}
        for mode in MODES:
            dest = path / mode
            row = read(dest / "build.json")
            require(
                store_bytes(dest / "state") == expected and digest(dest / "run") == row["elf"],
                "executable or history changed",
            )
            builds[mode] = row
        subjects_data[c.name] = {
            "builds": builds,
            "times": [read(path / f"round-{i}.json") for i in range(6)],
        }
    data = {
        "training": training,
        "inputs": INPUTS,
        "compiler": COMPILER,
        "subjects": subjects_data,
        "core": read(folder / "core.json"),
        "negative": [read(folder / f"negative-{i}/negative.json") for i in range(5)],
    }
    check(data, reference)
    with out.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(out) == data, "different archive")
    return data


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--run", type=Path)
    p.add_argument("--lean", type=Path)
    p.add_argument("--cpu", type=int)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    args = p.parse_args()
    reference = chain_trials.archive(forward.ARCHIVE)
    if args.run:
        require(args.cpu is not None and args.lean, "supply --lean and --cpu")
        folder = args.run.resolve()
        folder.mkdir(parents=True)
        lean = args.lean.resolve()
        (folder / "disp").symlink_to(lean)
        compiler = tools(folder, lean)
        fit(folder, compiler, reference)
        study.check_specs(folder, "paths", subjects())
        build(folder, compiler, folder / "state")
        for j in range(5):
            negative(folder / f"negative-{j}", compiler, folder / "state")
        repeat(folder, compiler, args.cpu)
        data = pack(folder, reference, args.archive)
    else:
        data = chain_trials.archive(args.archive)
    report = check(data, reference)
    print("Proof choices", report["qualifying"], report["groups"], "criterion", report["passed"])
    print("Equal proofs", report["optimal_pairs"], report["costs"])
    print("Verified", report["outputs"], "output checks")


if __name__ == "__main__":
    main()
