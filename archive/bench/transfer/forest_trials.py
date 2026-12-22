#!/usr/bin/env python
"""Do learned equations pay off on overlapping recursion with standalone I/O?"""

import argparse
import hashlib
import json
import os
import subprocess
from pathlib import Path
from random import Random
from statistics import median
from time import monotonic_ns

import activation
import carry
import chain_trials
import codecs_study as io
import forward_trials as forward
import frozen
import policies
import stream
import study
from forest import cases as spec
from study import HERE, ROOT, digest, read, require, save
from trees import encode

ARCHIVE = HERE / "results/forest.json.gz"
REPEAT = HERE / "results/forest-repeat.json.gz"
SOURCES = "f4136d363e33b5e7bec529dad979a9a73d97e9e0c06e5509e350e77afc42e0b7"
ORIGINAL = "91ee4a7e198ad60bbbdd90653ce4d15096e01460695b2414a6e7706c7d41cc9b"
NAMES = tuple(k for k, *_ in spec.PROGRAMS)
BANK = ("inventory", "fixed")
MANAGED = (*BANK, "learned")
TREATMENTS = ("reference", "carried")
REPETITIONS = 5


def subjects():
    text = "".join(
        q.name + " " + digest(q) + "\n" for q in sorted((HERE / "forest").glob("*")) if q.is_file()
    )
    require(hashlib.sha256(text.encode()).hexdigest() == SOURCES, "different subjects")
    require(digest(HERE / "results/forest-inputs.patch") == ORIGINAL, "changed rejection cases")
    return study.load_suite("forest")


def pin(cpu):
    os.sched_setaffinity(0, {cpu})
    require(frozen.key(ROOT) == forward.REVISION[0], "use the frozen compiler source")
    subjects()


def history(training):
    return forward.dual.histories(training, forward.REVISION, "f")["learned"]


def schedule():
    jobs = [(name, m) for name in NAMES for m in spec.LIMIT]
    Random(spec.SEED).shuffle(jobs)
    return jobs


def clean(message, root):
    return (
        str(message)
        .replace(str(root), "<run>")
        .replace(str(ROOT), "<repo>")
        .replace(str(root.parent), "<work>")[-500:]
    )


def generate(dest, tool, name, mode, ledger, pick):
    dest.mkdir(parents=True)
    store = dest / "state"
    store.mkdir()
    if mode in MANAGED:
        for key, content in ledger.items():
            (store / key).write_bytes(content)
    if pick is not None:
        io.select(store, pick)
    start = monotonic_ns()
    try:
        return io.build(tool, store, io.target("forest", name), spec.LIMIT[mode], dest / "run")
    except (ValueError, subprocess.TimeoutExpired) as e:
        return {"error": clean(e, dest.parents[2]), "process_ns": monotonic_ns() - start}


def log(i, name, mode, case, row):
    print(
        i, name, mode, case, row.get("law", row.get("error")), round(row["process_ns"] / 1e9, 2), flush=True
    )


def original(root, cpu, stock, bank, training):
    """Independent control without either new native codec or compiler entry."""
    pin(cpu)
    require((digest(stock), digest(bank)) == (forward.REVISION[1], forward.BANK[1]), "other controls")
    root.mkdir()
    _, ledger = history(training)
    record = {"cpu": cpu, "sources": SOURCES, "rows": {k: {} for k in NAMES}}
    for i, (name, mode) in enumerate(schedule()):
        tool = bank if mode in BANK else stock
        row = generate(root / name / mode, tool, name, mode, ledger, None)
        record["rows"][name][mode] = row
        log(i, name, mode, "original", row)
        save(root / "builds.json", record)
    return record


# Every mode gets one comparison of the two compilers. Repeat the learned
# path in alternating order, in fresh processes and stores each time.
def plan():
    for j in range(REPETITIONS):
        for i, (name, mode) in enumerate(schedule()):
            if j and mode != "learned":
                continue
            order = TREATMENTS[::-1] if (i + j) % 2 else TREATMENTS
            yield j, name, mode, order


def compare_builds(root, cpu, compilers, training, fit):
    pin(cpu)
    require({k: digest(p) for k, p in compilers.items()} == carry.compilers(), "wrong compiler")
    _, ledger = history(training)
    pick = io.validate_fit(fit)
    require(pick != "none", "no native I/O choice")
    directory = root / "trials"
    directory.mkdir()
    data = {"cpu": cpu, "compilers": carry.compilers(), "trials": []}
    established = {}
    for round_id, name, mode, order in plan():
        target = directory / name / mode
        record = {"name": name, "mode": mode, "round": round_id, "rows": {}}
        for label in order:
            compiler = compilers[label + ("-bank" if mode in BANK else "")]
            path = target / (label + str(round_id))
            row = generate(path, compiler, name, mode, ledger, pick)
            log(round_id, name, mode, label, row)
            record["rows"][label] = row
            if "error" not in row:
                identity = io.core(row) | {"elf": row["elf"]}
                require(established.setdefault((name, mode), identity) == identity, "compiler changed answer")
        data["trials"].append(record)
        save(directory / "builds.json", data)
    return data


def repeats(records):
    by_name = {name: {m: [] for m in spec.LIMIT} for name in NAMES}
    for (idx, name, mode, order), group in zip(plan(), records, strict=True):
        require((group["round"], group["name"], group["mode"]) == (idx, name, mode), "wrong compile sequence")
        require(group["rows"].keys() == set(order), "missing compiler")
        # Store label order explicitly in the reconstruction, independent of JSON key order.
        by_name[name][mode].append(group["rows"])
    return by_name


def binaries(root):
    raw = read(root / "original/builds.json")["rows"]
    pairs = repeats(read(root / "trials/builds.json")["trials"])
    for name in NAMES:
        files, aliases, extra = {}, {}, {}
        for mode in spec.LIMIT:
            pair = pairs[name][mode][0]
            for kind, row, path in (
                ("original", raw[name][mode], root / "original" / name / mode / "run"),
                ("trained", pair["carried"], root / "trials" / name / mode / "carried0/run"),
            ):
                if "error" in row:
                    continue
                sha = row["elf"]
                require(digest(path) == sha, "changed output")
                files[sha] = path
                aliases[mode + "-" + kind] = sha
            if mode + "-original" in aliases and mode + "-trained" in aliases:
                extra[mode] = [files[aliases[mode + "-" + k]] for k in ("original", "trained")]
        yield name, files, aliases, extra


def samples(name, level, lane):
    for args, out in spec.requests(name, level, lane):
        yield b"".join(map(encode, args)), encode(out)


def sequence():
    h = hashlib.sha256()
    for c in subjects():
        h.update(c.name.encode())
        for args, out in c.checks:
            h.update(b"".join(map(encode, args)) + encode(out))
        for lane in range(2):
            for level in spec.LEVELS:
                for payload, out in samples(c.name, level, lane):
                    h.update(payload + out)
    return h.hexdigest()


def exercise(file, case):
    count = 0
    for args, out in case.checks:
        inp, answer = b"".join(map(encode, args)), encode(out)
        for instrumented in (False, True):
            study.execute(file, inp, answer, instrumented)
            count += 1
    for level in spec.LEVELS:
        payload, answer = next(samples(case.name, level, 0))
        io.validate_inputs(file, payload, answer)
        count += 5
    return count


def layout_checks(root, chosen):
    start = monotonic_ns()
    cases = {c.name: c for c in subjects()}
    evidence = {}
    for name, files, _, pairs in binaries(root):
        programs = {}
        layouts = {}
        for mode, (plain, active) in pairs.items():
            layouts[mode] = io.verify_install(plain.read_bytes(), active.read_bytes(), chosen)
        for sha, path in files.items():
            try:
                programs[sha] = exercise(path, cases[name])
            except (ValueError, RuntimeError, subprocess.TimeoutExpired) as exc:
                programs[sha] = clean(exc, root)
        evidence[name] = {"views": layouts, "checks": programs}
        print(
            "validated",
            name,
            len(files),
            [r for r in programs.values() if not isinstance(r, int)],
            flush=True,
        )
    save(root / "layouts.json", {"programs": evidence, "elapsed_ns": monotonic_ns() - start})


def measure(root, cpu, lane):
    pin(cpu)
    require(lane in (0, 1), "bad lane")
    evidence = read(root / "layouts.json")["programs"]
    doc = {"cpu": cpu, "sequence": sequence(), "rows": {}}
    for name, files, aliases, _ in binaries(root):
        start = monotonic_ns()
        results = {}
        for level in spec.LEVELS:
            groups = io.order(aliases, lane, name, level)
            times = {sha: [] for sha in files}
            for (payload, answer), order in zip(samples(name, level, lane), groups, strict=True):
                for sha in order:
                    if type(evidence[name]["checks"][sha]) != int or not isinstance(times[sha], list):
                        continue
                    try:
                        times[sha].append(study.execute(files[sha], payload, answer, False))
                    except (RuntimeError, ValueError, subprocess.TimeoutExpired) as e:
                        times[sha] = {"error": clean(e, root), "partial": times[sha]}
            results[level] = times
        doc["rows"][name] = results
        print(cpu, name, len(files), round((monotonic_ns() - start) / 1e9, 2), flush=True)
        save(root / f"lane-{lane}.json", doc)
    return doc


SEQUENCE = "9676f38fb0d2d039adcdfddf7a2f2bf28bee2e9f50a489d27c1c4c87390274c7"


def valid_sha(value):
    return isinstance(value, str) and len(value) == 64 and all(c in "0123456789abcdef" for c in value)


def existing(reference):
    known = {r["program"] for r in history(reference["training"])[0]["examples"]}
    for table in reference["replayed"].values():
        known.update(r["learned"]["program"] for r in table.values())
    known.update(r["builds"]["learned"]["program"] for r in reference["runs"][0]["rows"].values())
    return known


def validate_row(b, m, state, saved):
    require(type(b["process_ns"]) == int and b["process_ns"] > 0, "missing command time")
    if "error" in b:
        require(b["error"] and len(b) == 2, "broken error record")
        return
    require(all(valid_sha(b[k]) for k in ("program", "graph", "elf")), "bad digest")
    require(b["state"] == (state if m in MANAGED else "-") and b["proof_state"] == "-", "changed ledger")
    total = sum(int(b[k + "_ns"]) for k in ("prepare", "search", "emit"))
    require(0 < total <= b["process_ns"] and 0 <= int(b["proof_ns"]) <= int(b["search_ns"]), "bad timing")
    n = int(b["sites"])
    require(0 <= int(b["attempts"]) <= n * spec.LIMIT[m] and b["builtin"] == "0", "different budget")
    if m == "plain":
        require(n == 0 and b["program"] == b["graph"] and b["law"] == "-", "changed plain program")
    if n:
        laws = b["law"].split(",")
        ranks = list(map(int, b["rank"].split(",")))
        require(len(laws) == len(ranks) == len(b["feature"].split(",")) == n, "incomplete sites")
        require(int(b["attempts"]) == n * spec.LIMIT[m], "short search")
        for k, r in zip(laws, ranks, strict=True):
            if k == "-":
                require(r == 0, "false solution")
            else:
                require(1 <= r <= spec.LIMIT[m], "rank outside prefix")
                if m in BANK:
                    require(saved[r - 1] == k, "different inventory order")
        count = sum(k != "-" for k in laws)
        require(count <= int(b["valid"]) <= int(b["attempts"]), "impossible number of solutions")
        require((b["graph"] != b["program"]) == (count > 0) == (int(b["proof_ops"]) > 0), "missing evidence")


def check_builds(record, reference, choice):
    raw = record["original"]
    compiled = record["paired"]
    main = history(reference["training"])[0]
    state = main["active"]["equations"]
    keys = [
        h["law"] for h in reversed(main["examples"]) if h["phase"] == "train" and h["feature"] != "direct"
    ]
    require(len(keys) == len(set(keys)) == 5, "changed training")
    require(raw["sources"] == SOURCES and set(raw["rows"]) == set(NAMES), "wrong source manifest")
    require(compiled["compilers"] == carry.compilers(), "unknown comparison")
    receipts = repeats(compiled["trials"])
    validation = record["validation"]
    require(
        set(validation["programs"]) == set(NAMES) and validation["elapsed_ns"] > 0, "missing verification"
    )
    extra = sum(48 + io.BODIES[m][0] for m in io.METHODS[choice])
    known = existing(reference)
    checked = 0
    aliases = {}
    builds = {}
    problems = []
    all_commands = set()
    for name in NAMES:
        rows = raw["rows"][name]
        require(set(rows) == spec.LIMIT.keys(), "missing build")
        checks = validation["programs"][name]
        programs = set()
        images = {}
        changed = {}
        elapsed = {}
        for mode in spec.LIMIT:
            linked = receipts[name][mode]
            all_rows = [rows[mode], *(r[k] for r in linked for k in TREATMENTS)]
            for item in all_rows:
                validate_row(item, mode, state, keys)
                require(item["process_ns"] not in all_commands, "reused build")
                all_commands.add(item["process_ns"])
            available = [r for r in all_rows if "error" not in r]
            programs.update(r["program"] for r in available)
            if len(available) != len(all_rows):
                problems.append([name, mode, "compilation"])
            require(
                len({json.dumps(io.core(r), sort_keys=True) for r in available}) <= 1, "changed derivation"
            )
            require(
                len({r["elf"] for r in all_rows[1:] if "error" not in r}) <= 1, "different compilers' output"
            )
            for kind, row in (("original", rows[mode]), ("trained", linked[0]["carried"])):
                if "error" not in row:
                    images[mode + "-" + kind] = row["elf"]
            if mode + "-original" in images and mode + "-trained" in images:
                require(images[mode + "-original"] != images[mode + "-trained"], "missing native I/O")
                changed[mode] = extra
            elapsed[mode] = [r["carried"]["process_ns"] for r in linked]
        require(len(programs) <= 1 and not programs.intersection(known), "repeated or inconsistent program")
        known.update(programs)
        require(
            checks["views"] == changed and checks["checks"].keys() == set(images.values()),
            "unchecked executable",
        )
        for count in checks["checks"].values():
            if type(count) == str and count:
                problems.append([name, "verification", count])
            else:
                require(count == 22, "incomplete verification")
                checked += count
        builds[name] = elapsed
        aliases[name] = images
    return receipts, aliases, problems, checked, builds


def validate_times(record, aliases, problems):
    require(sequence() == SEQUENCE and len(record["lanes"]) == 2, "different inputs")
    seen = set()
    cpus = set()
    total = 0
    for i, run in enumerate(record["lanes"]):
        require(run["sequence"] == SEQUENCE and set(run["rows"]) == set(NAMES), "wrong programs or inputs")
        cpus.add(run["cpu"])
        for name in NAMES:
            r = run["rows"][name]
            require(set(r) == set(spec.LEVELS), "missing size")
            for level, times in r.items():
                require(times.keys() == set(aliases[name].values()), "different images")
                for sha, series in times.items():
                    if isinstance(series, dict):
                        require(series["error"] and len(series["partial"]) < spec.SAMPLES, "broken failure")
                        problems.append([name, level, series["error"]])
                        series = series["partial"]
                    elif not series and isinstance(
                        record["validation"]["programs"][name]["checks"][sha], str
                    ):
                        continue
                    else:
                        require(len(series) == spec.SAMPLES, "missing samples")
                    require(all(type(t) == int and t > 0 for t in series), "bad sample")
                    if series:
                        require(tuple(series) not in seen, "reused timing")
                        seen.add(tuple(series))
                        total += len(series)
    require(len(cpus) == 2, "missing second core")
    return total


def speed(series, baseline, target):
    def relative(left, right):
        return study.compare({"reference": left, "learned": right}, "reference")

    before, after = series[baseline], series[target]
    return {
        **relative(before, after),
        "loss": relative(after, before)["win"],
        "before": median(before),
        "after": median(after),
    }


def evaluate(record, aliases, builds, problems, reference):
    prior_profiles = {r["feature"] for r in history(reference["training"])[0]["examples"]}
    subjects_by_name = {c.name: c for c in subjects()}
    by_name = {}
    for name in NAMES:
        subject = subjects_by_name[name]
        row = {"group": subject.group, "description": subject.description, "qualified": False}
        by_name[name] = row
        if any(p[0] == name for p in problems):
            continue
        labels = aliases[name]
        b = builds[name]
        item = b["learned"][0]["carried"]
        times = policies.assess(
            [(p["reference"]["process_ns"], p["carried"]["process_ns"]) for p in b["learned"]]
        )
        row.update(
            compiler=times,
            features=item["feature"],
            fresh=item["feature"] not in prior_profiles,
            law=item["law"],
            attempts=int(item["attempts"]),
            operations=int(item["proof_ops"]),
            wide=b["wide"][0]["carried"]["rank"],
            matches=[m for m in spec.LIMIT if labels[m + "-trained"] == labels["learned-trained"]],
        )
        for level in spec.LEVELS:
            metrics = {}
            for key, source in labels.items():
                if key == "learned-trained":
                    continue
                pairs = [
                    speed(run["rows"][name][level], source, labels["learned-trained"])
                    for run in record["lanes"]
                ]
                metrics[key] = {
                    "win": all(x["win"] for x in pairs),
                    "loss": all(x["loss"] for x in pairs),
                    "cores": pairs,
                }
            row[level] = metrics
        row["qualified"] = (
            subject.group != "dependent"
            and item["law"] != "-"
            and row["attempts"] == 1
            and all(row["large"][k + "-trained"]["win"] for k in ("plain", "ten"))
        )
    groups = sorted({r["group"] for r in by_name.values()} - {"dependent"})
    wins = [k for k, r in by_name.items() if r["qualified"]]
    full = [g for g in groups if all(r["qualified"] for r in by_name.values() if r["group"] == g)]
    return {
        "rows": by_name,
        "wins": wins,
        "groups": full,
        "goal": len(wins) >= 4 and len(full) >= 2 and not problems,
    }


def proved(raw):
    import portable

    return portable.reference(
        {
            k: dict(v["learned"], valid=int(v["learned"]["valid"]))
            for k, v in raw["rows"].items()
            if "error" not in v["learned"]
        }
    )


def proof_check(root, recorder, checker, training):
    import portable
    import witness

    start = monotonic_ns()
    ref = proved(read(root / "original/builds.json"))
    records = portable.collect(recorder, root / "evidence", training, "forest", ref)
    audit_start = monotonic_ns()
    corpus = portable.corpus(records)
    witness.verify(
        checker, root / "replayed", ref, records, suite="forest", observer=portable.OBSERVER, corpus=corpus
    )
    save(
        root / "proof-check.json",
        {
            "proofs": records,
            "corpus": corpus,
            "collect_ns": audit_start - start,
            "replay_ns": monotonic_ns() - audit_start,
        },
    )


# Subsequent deployment simulation on the same eight applications. All
# clients have access to the same optimizer and validated native I/O.
BATCHES = 2048
MIX = ("small", "medium", "large", "large")


def workload(aliases, run=None):
    values = Random(7120265)
    shuffle = Random(7120266)
    lengths = {k: n for k, _, _, n in spec.PROGRAMS}
    order = {}
    seen = {n: set() for n in NAMES}
    frame = hashlib.sha256()
    sequence_hash = hashlib.sha256()
    for start in range(0, BATCHES, len(MIX)):
        for offset, level in enumerate(values.sample(MIX, len(MIX))):
            step = start + offset
            for name in values.sample(NAMES, len(NAMES)):
                n = {"small": 8, "medium": lengths[name] * 2 // 3, "large": lengths[name]}[
                    level
                ] - values.randrange(3)
                args, output = spec.example(name, n, values.getrandbits(64))
                payload, answer = b"".join(map(encode, args)), encode(output)
                key = hashlib.sha256(payload).digest()
                seen[name].add(key)
                frame.update(f"{step}/{name}/{level}/".encode() + key + hashlib.sha256(answer).digest())
                images = sorted({aliases[name][m + "-trained"] for m in spec.LIMIT})
                if step % 2:
                    order[name].reverse()
                else:
                    order[name] = shuffle.sample(images, len(images))
                for sha in order[name]:
                    sequence_hash.update(f"{step}/{name}/{sha}".encode())
                    if run:
                        run(name, sha, payload, answer)
            if run and (step + 1) % 128 == 0:
                print("Verified", step + 1, "batches", flush=True)
    return {
        "inputs": frame.hexdigest(),
        "order": sequence_hash.hexdigest(),
        "unique": {k: len(v) for k, v in seen.items()},
    }


def deploy(root, cpu):
    pin(cpu)
    paths = {}
    times = {}
    aliases = {}
    for name, files, images, _ in binaries(root):
        checks = read(root / "layouts.json")["programs"][name]["checks"]
        require(all(n == 22 for n in checks.values()), "failed verification")
        paths[name] = files
        aliases[name] = images
        times[name] = {images[m + "-trained"]: [] for m in spec.LIMIT}

    def execute(name, sha, payload, answer):
        times[name][sha].append(study.execute(paths[name][sha], payload, answer, False))

    manifest = workload(aliases, execute)
    require(
        all(digest(p) == sha for files in paths.values() for sha, p in files.items()), "executable changed"
    )
    save(root / "stream.json", dict(manifest, cpu=cpu, times=times))


def charges(run, aliases, receipts, training_ns):
    manifest = workload(aliases)
    require(
        {k: run[k] for k in manifest} == manifest and set(run["times"]) == set(NAMES),
        "changed request stream",
    )
    distinct = set()
    for name, r in run["times"].items():
        require(r.keys() == {aliases[name][m + "-trained"] for m in spec.LIMIT}, "wrong image")
        for a in r.values():
            require(len(a) == BATCHES and all(type(n) == int and n > 0 for n in a), "invalid request time")
            require(tuple(a) not in distinct, "copied measurements")
            distinct.add(tuple(a))
    batch_costs = {}
    build_ns = {}
    for m in spec.LIMIT:
        results = [run["times"][k][aliases[k][m + "-trained"]] for k in NAMES]
        batch_costs[m] = list(map(sum, zip(*results, strict=True)))
        build_ns[m] = sum(receipts[k][m][0]["carried"]["process_ns"] for k in NAMES)
    table = {}
    for m in spec.LIMIT:
        fit = training_ns if m in MANAGED else 0
        delta = fit + build_ns[m] - training_ns - build_ns["learned"]
        last = 0 if delta <= 0 else -1
        for i, (a, b) in enumerate(zip(batch_costs[m], batch_costs["learned"], strict=True), 1):
            delta += a - b
            if delta <= 0:
                last = i
        t = sum(batch_costs[m])
        table[m] = {
            "training": fit,
            "build": build_ns[m],
            "runtime": t,
            "total": fit + build_ns[m] + t,
            "saving": delta,
            "since": last + 1 if last < BATCHES else None,
            "same": sum(v[m + "-trained"] == v["learned-trained"] for v in aliases.values()),
        }
    return {
        "costs": table,
        "executions": BATCHES * len(distinct),
        "requests": BATCHES * len(NAMES),
        "unique": manifest["unique"],
        "cpu": run["cpu"],
    }


PROOFS = "743762dac2ec388350b0866230c6f7bee10a02bc17e614cfcd9a41f7cc06ad92"


def audit_install(record, selection):
    source = record["carried"]
    cost = carry.verify_provenance(source, selection)
    for tag in TREATMENTS:
        bank = record[tag + "-bank"]
        methods = ["checked Program.encode_tree", "checked Program.decode_tree"]
        if tag == "carried":
            methods.extend("verified " + n for n in source["names"])
        require(
            bank["digest"] == carry.compilers()[tag + "-bank"] and bank["log"] == methods,
            "unverified inventory control",
        )
        require(bank["elapsed_ns"] > 0, "unmetered build")
    return cost


def check(record, reference, selection):
    import portable
    import witness

    setup = audit_install(record["install"], selection)
    choice = io.validate_fit(record["io"])
    require(choice != "none", "missing I/O validation")
    receipts, aliases, problems, verified, _ = check_builds(record, reference, choice)
    proof = record["proof"]
    require(
        proof["corpus"] == PROOFS and min(proof["collect_ns"], proof["replay_ns"]) > 0,
        "missing portable proof check",
    )
    evidence = witness.check(proof["proofs"], proved(record["original"]), portable.OBSERVER, PROOFS)
    count = validate_times(record, aliases, problems)
    rows = evaluate(record, aliases, receipts, problems, reference)
    result = dict(
        rows, evidence=evidence, outputs=verified, samples=count, problems=problems, install_ns=setup
    )
    if problems:
        require(record["stream"] is None, "deployed after failures")
    else:
        result["deployment"] = charges(
            record["stream"], aliases, receipts, stream.training(reference)["learned"]
        )
    return result


def compare_replay(first, repeat):
    """Both runs are checked independently. Keep the outcomes fixed while allowing fresh timings."""

    def signatures(record):
        for name in NAMES:
            for mode in spec.LIMIT:
                row = record["original"]["rows"][name][mode]
                yield io.core(row), row.get("elf")
        for trial in record["paired"]["trials"]:
            for tag in TREATMENTS:
                row = trial["rows"][tag]
                yield io.core(row), row.get("elf")

    require(list(signatures(first)) == list(signatures(repeat)), "different builds on replay")
    require(first["proof"]["proofs"] == repeat["proof"]["proofs"], "different replayed proof")
    a, b = first["stream"], repeat["stream"]
    require(a and b, "no deployment on replay")
    require(all(a[k] == b[k] for k in ("order", "inputs", "unique")), "different deployment")
    require(a["times"] != b["times"], "reused timings")


def measurements(root, installed, fit):
    return {
        "install": installed,
        "io": fit,
        "original": read(root / "original/builds.json"),
        "proof": read(root / "proof-check.json"),
        "paired": read(root / "trials/builds.json"),
        "validation": read(root / "layouts.json"),
        "lanes": [read(root / f"lane-{i}.json") for i in range(2)],
        "stream": read(root / "stream.json") if (root / "stream.json").exists() else None,
    }


def pack(root, installed, fit, reference, selection, out):
    import replication

    data = measurements(root, installed, fit)
    checked = check(data, reference, selection)
    with out.open("xb") as f:
        f.write(replication.compress(data))
    require(chain_trials.archive(out) == data, "changed archive")
    return checked


def replay(root, args, reference, selection):
    import ranking
    import witness

    base = args.codecs.resolve()
    fit = read(base / "fit/trained.json")
    training = reference["training"]
    lean = args.lean.resolve()
    candidate = carry.bundle(root / "combined", base, lean, training, selection, fit)
    compiled = {"reference": base / "optimizer", "carried": candidate / "optimizer"}
    receipts = {"carried": read(candidate / "installed.json")}
    for name, packer in (("reference-bank", base / "compiler"), ("carried-bank", candidate / "packer")):
        receipts[name] = carry.inventory(root / name, base, packer)
        compiled[name] = root / name / "optimizer"
    audit_install(receipts, selection)
    bank = args.bank or ranking.build(root / "inventory", lean, "forward", forward.BANK)
    recorder = args.recorder or witness.recorder(root / "observer", lean, "forward")
    checker = args.checker or witness.build(root / "checker", lean)
    original(root / "original", args.cpu[0], args.stock.resolve(), bank.resolve(), training)
    proof_check(root, recorder.resolve(), checker.resolve(), training)
    compare_builds(root, args.cpu[0], compiled, training, fit)
    layout_checks(root, io.validate_fit(fit))
    for lane, cpu in enumerate(args.cpu):
        measure(root, cpu, lane)
    data = measurements(root, receipts, fit)
    _, aliases, problems, _, _ = check_builds(data, reference, io.validate_fit(fit))
    validate_times(data, aliases, problems)
    if not problems:
        deploy(root, args.cpu[0])
    return pack(root, receipts, fit, reference, selection, args.archive)


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    p.add_argument("--cpu", type=int, nargs=2)
    for option in ("run", "codecs", "lean", "stock", "bank", "recorder", "checker"):
        p.add_argument("--" + option, type=Path)
    args = p.parse_args()
    reference = chain_trials.archive(forward.ARCHIVE)
    selection = chain_trials.archive(activation.ARCHIVE)["selection"]
    if args.run:
        require(
            args.cpu and len(set(args.cpu)) == 2 and all((args.codecs, args.lean, args.stock)),
            "supply two CPUs, --codecs, --lean and --stock",
        )
        require(not args.archive.exists() and not args.run.exists(), "choose fresh output paths")
        result = replay(args.run.resolve(), args, reference, selection)
    else:
        result = check(chain_trials.archive(args.archive), reference, selection)
    print(json.dumps(result, sort_keys=True))


if __name__ == "__main__":
    main()
