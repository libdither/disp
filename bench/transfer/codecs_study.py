"""Choose a subset of two verified native views on two ordinary unary list programs."""

import argparse
import gzip
import hashlib
import json
import os
import re
import shutil
import subprocess
from functools import lru_cache
from pathlib import Path
from random import Random
from statistics import median
from time import monotonic_ns

import audit
import chain_trials
import engines
import forward_trials as forward
import frozen
import robustness
import study
from forward import cases as fresh
from study import HERE, ROOT, digest, fields, read, require, save
from trees import encode, nat, nats, sequence
from windows import cases as chains

ARCHIVE = HERE / "results/codecs.json.gz"
SEED = 672371839
LIBRARY = "ece3585bc4e99c8bd218862c4d129b571e28c4fa8ed56242e959392c73942b60"
UTILS = (
    "raw_nth",
    "raw_rev_acc",
    "raw_rev",
    "raw_append",
    "raw_len",
    "raw_assoc_lookup",
    "raw_assoc_set",
    "raw_mem",
    "raw_list_set_at",
    "raw_str_concat",
)
SIZES = {n: s for n, _, _, s in fresh.PROGRAMS}
SUITES = {"library": UTILS, "windows": tuple(robustness.FAMILY), "forward": tuple(SIZES)}
BUDGETS = {
    "library": {"plain": 0},
    "windows": {"learned": 1},
    "forward": {"plain": 0, "learned": 1, "ten": 10, "wide": 51},
}
SCHEDULE = ("small", "large")
N = 15
MARKS = (None, (None,), (None, None), ((None,),), (None, (None,)), ((None,), None))


def utility(name, n, rng):
    items = rng.choices(MARKS, k=n)
    tail = rng.choices(MARKS, k=5)
    xs = sequence(items)
    value = (None, (None, None))
    pos = rng.choice([n, n - 1, n // 2, 0])
    if name == "raw_nth":
        return (xs, nat(pos)), items[pos] if pos < n else None
    if name == "raw_list_set_at":
        if pos < n:
            items[pos] = value
        return (xs, nat(pos), value), sequence(items)
    if name == "raw_rev":
        return (xs,), sequence(reversed(items))
    if name == "raw_rev_acc":
        return (xs, sequence(tail)), sequence(items[::-1] + tail)
    if name == "raw_append":
        return (xs, sequence(tail)), sequence(items + tail)
    if name == "raw_len":
        return (xs,), nat(n)
    if name == "raw_str_concat":
        rows = [items[i : i + 3] for i in range(0, n, 3)]
        return (sequence(map(sequence, rows)),), xs
    key = nat(4)
    if pos < n:
        items[pos] = key
    if name == "raw_mem":
        return (sequence(items), key), None if pos < n else (None,)
    pairs = list(zip(items, rng.choices(MARKS, k=n), strict=True))
    args = (sequence(pairs), key)
    if name == "raw_assoc_lookup":
        return args, (pairs[pos][1],) if pos < n else None
    if name == "raw_assoc_set":
        pairs[pos : pos + 1] = [(key, value)]
        return (*args, value), sequence(pairs)
    raise ValueError(name)


def requests(suite, name, level, lane):
    seed = (
        SEED
        + 100000 * list(SUITES).index(suite)
        + 1000 * SUITES[suite].index(name)
        + 200 * SCHEDULE.index(level)
        + lane
    )
    rng = Random(seed)
    size = SIZES.get(name, 1152 if suite == "windows" else 1024)
    for j in range(N):
        n = (17 if level == "small" else size - 2 * N + 1) + j * 2 + lane
        if suite == "library":
            args, out = utility(name, n, rng)
        elif suite == "forward":
            args, out = fresh.example(name, n, rng.getrandbits(63))
        else:
            family = robustness.FAMILY[name]
            inp = range(n) if family == "clock" else [rng.randrange(4) for _ in range(n)]
            args, out = getattr(chains, family)(name, inp, rng.randrange(4))
        yield b"".join(map(encode, args)), encode(out)


def subjects():
    with frozen.library() as root:
        source = root / "lib/raw_util.disp"
        require(digest(source) == LIBRARY, "other utilities")
        lines = source.read_text().splitlines()
        selected = tuple(m[1] for l in lines if (m := re.match(r"raw (?:rec )?(\w+) : \{\w+ : List\(", l)))
        require(selected == UTILS, "incomplete list sample")
    require(tuple(c.name for c in forward.subjects()) == SUITES["forward"], "changed forwarding cohort")
    require({c.name for c in chain_trials.subjects("windows")} == set(SUITES["windows"]), "changed chains")


@lru_cache(maxsize=1)
def inputs():
    subjects()
    h = hashlib.sha256()
    for suite, names in SUITES.items():
        for name in names:
            seen = set()
            for level in SCHEDULE:
                for lane in range(2):
                    for payload, output in requests(suite, name, level, lane):
                        token = hashlib.sha256(payload).digest()
                        require(token not in seen, "reused input for " + name)
                        seen.add(token)
                        h.update(name.encode() + token + hashlib.sha256(output).digest())
    return h.hexdigest()


METHODS = {"none": (), "encode": ("encode",), "decode": ("decode",), "both": ("encode", "decode")}
TRAIN = {
    "a": "train/echo:echo",
    "b": "train/punctuate:annotate",
    "c": "validate/frame:framed",
    "d": "validate/label:tagged",
}
OPT = "4c0e1b803f7514ad5266ca4eeea12518f2d4b2e530f7d94f408df45d1e695d0a"
JUDGE = "652b250e5f57ead2812937e6e31b8b83703b410d49062bb76a3db7e51afc13a8"


def examples(tag):
    rng = Random(66983457 + ord(tag))
    xs = [rng.randrange(4) for _ in range(768)]
    out = {
        "a": [1] + [x + 1 for x in xs[::-1] for _ in range(2)] + [1],
        "b": [y for x in xs for y in (x + 1, 1)],
        "c": [y for x in xs for y in (0, x, 0)] + [0],
        "d": [y for x in xs[::-1] for y in (0, x, 0, 1)],
    }
    return encode(nats(xs)), encode(nats(out[tag]))


def key(pick):
    return hashlib.sha256(("io-views-v1:" + pick).encode()).hexdigest()


def select(store, pick):
    (store / "io-active").write_text(key(pick))
    (store / key(pick)).write_text(pick)


def invoke(cmd, path=ROOT, limit=600):
    start = monotonic_ns()
    result = subprocess.run(
        cmd,
        check=False,
        capture_output=True,
        timeout=limit,
        cwd=path,
        env=dict(os.environ, DISP_ROOT=str(path)),
    )
    dt = monotonic_ns() - start
    require(
        result.returncode == 0 and not result.stderr,
        str((cmd, result.returncode, result.stderr[-400:], result.stdout[-256:])),
    )
    return result.stdout.decode().splitlines(), dt


def build(exe, work, target, fuel, out):
    suite, entry = target.split(":")
    log, elapsed = invoke(
        [
            exe,
            "opt",
            "--recursive",
            "--derive",
            "--target="
            + (suite if suite.startswith("lib/") else "bench/transfer/" + suite)
            + ".disp:"
            + entry,
            "--fuel=" + str(fuel),
            "--out=" + str(out),
            "--state-dir=" + str(work),
        ]
    )
    require(len(log) == 1, "unexpected output")
    return dict(fields(log[0]), elf=digest(out), process_ns=elapsed)


def fit(root, tool, judge):
    require(digest(tool) == OPT and digest(judge) == JUDGE, "other tools")
    root.mkdir()
    data = {"optimizer": OPT, "selector": JUDGE, "builds": {}}
    for i, tag in enumerate(TRAIN):
        spec = TRAIN[tag]
        path = root / tag
        path.mkdir()
        inp, oracle = examples(tag)
        (path / "input").write_bytes(inp)
        (path / "output").write_bytes(oracle)
        data["builds"][tag] = {}
        methods = list(METHODS)
        for name in methods[i:] + methods[:i]:
            store = path / ("state-" + name)
            store.mkdir()
            select(store, name)
            result = build(tool, store, spec, 10, path / name)
            data["builds"][tag][name] = result
            print(tag, spec, name, result["law"], round(result["process_ns"] / 1e9, 3), flush=True)
            save(root / "training.json", data)
    lines, dt = invoke([judge, root], limit=600)
    print(*lines, sep="\n", flush=True)
    data.update(log=lines, search_ns=dt)
    save(root / "training.json", data)
    return data


SEQUENCE = "89db9d3176339f16111e60d7a536cd68b2a45938364622964f3ad04f737c13d2"
BODIES = {
    "encode": (
        1041,
        "528e7e9966961f8501110ce3fd758bdff1700302ca92c4d2fb233753dea76229",
        "69d02d946bf024e9f8204abcd4cfd109b2f948baa700e6d472863f0b708e25dd",
    ),
    "decode": (
        4463,
        "b3e6b96d5ce56041e3589cb18e80dff114a9a2b0569f22d94d51aca0486fd70c",
        "c38a300f56ef6ec2451433da6131f5f3bb74d65e9914be1db144b6084c06d585",
    ),
}


def verify_install(plain, changed, pick):
    names = METHODS[pick]
    before = engines.layout(plain, 1)
    after = engines.layout(changed, 1 + len(names))
    require(before[1] == after[1] and before[-1] == after[-1], "changed serialized program or startup")
    code, _, values, slots, _ = after
    require(
        slots[0] == before[3][0] and values.startswith(before[2]) and code.startswith(before[0]),
        "application changed",
    )
    offset = len(before[0])
    const = len(before[2])
    for name, (handle, address, idx, arity) in zip(names, slots[1:], strict=True):
        n, expected, _ = BODIES[name]
        require(
            handle > 0 and address == 4194304 + 125 + offset and idx == const and arity == 131073,
            "bad descriptor",
        )
        require(audit.sha(code[offset : offset + n]) == expected, "changed codec bytes")
        offset += n
        const += 16
    require(
        len(code) == offset and len(values) == const and len({r[0] for r in slots}) == len(slots),
        "extra code",
    )
    return len(changed) - len(plain)


def core(r):
    return {k: v for k, v in r.items() if not k.endswith("_ns") and k != "elf"}


def validate_fit(data):
    require(
        data["optimizer"] == OPT and data["selector"] == JUDGE and data["builds"].keys() == TRAIN.keys(),
        "other setup",
    )
    seen = set()
    for variants in data["builds"].values():
        require(variants.keys() == METHODS.keys(), "missing option")
        for r in variants.values():
            require(
                core(r) == core(variants["none"]) and 0 < int(r["emit_ns"]) <= r["process_ns"],
                "modified program",
            )
            require(r["state"] == "-" and r["elf"] not in seen, "reused training executable")
            seen.add(r["elf"])
    lines = iter(data["log"])
    total = 0

    def measure(stage, method):
        nonlocal total
        action, name, pick, saving, *times = next(lines).split()
        require((action, name, pick) == ("measure", stage, method) and len(times) == 5, "different samples")
        pairs = [tuple(map(int, s.split("/"))) for s in times]
        require(all(len(p) == 2 and min(p) > 0 for p in pairs), "invalid pair")
        total += sum(a + b for a, b in pairs)
        gains = [a - b for a, b in pairs]
        useful = sum(20 * (a - b) >= a for a, b in pairs) >= 3 and sum(g > 0 for g in gains) >= 4
        value = median(gains) if useful else 0
        require(int(saving) == value, "incorrect savings")
        return value

    groups = {k: [measure(t, k) for t in "ab"] for k in list(METHODS)[1:]}
    good = {k: sum(v) for k, v in groups.items() if min(v) > 0}
    if not good:
        require(list(lines) == ["retained"], "unexpected selection")
        return "none"
    selected = max(good, key=good.get)
    require(next(lines) == "selected " + selected, "changed winner")
    validated = [measure(t, selected) for t in "cd"]
    require(0 < total <= data["search_ns"], "incomplete selection cost")
    accepted = min(validated) > 0
    require(list(lines) == ["saved " + key(selected) if accepted else "retained"], "invalid choice")
    return selected if accepted else "none"


def target(suite, name):
    return ("lib/raw_util" if suite == "library" else suite + "/" + name) + ":" + name


def schedule():
    tasks = [(s, k, m) for s, ns in SUITES.items() for k in ns for m in BUDGETS[s]]
    rng = Random(SEED)
    rng.shuffle(tasks)
    for i, (s, k, m) in enumerate(tasks):
        yield s, k, m, ["original", "trained"][:: 1 if i % 2 else -1]


def assemble(output, stock, pilot, fit_dir, ledger):
    require(
        digest(stock) == forward.REVISION[1]
        and digest(pilot) == OPT
        and frozen.key(ROOT) == forward.REVISION[0],
        "unfrozen compiler",
    )
    require(inputs() == SEQUENCE, "changed inputs")
    data = read(fit_dir / "trained.json")
    pick = validate_fit(data)
    require(pick != "none", "no codec selection passed validation")
    output.mkdir()
    rows = {s: {k: {} for k in ns} for s, ns in SUITES.items()}
    for i, (s, k, m, order) in enumerate(schedule()):
        path = output / k
        path.mkdir(exist_ok=True)
        kinds = {}
        for kind in order:
            store = path / (m + "-store-" + kind)
            if m == "learned":
                shutil.copytree(ledger, store)
            else:
                store.mkdir()
            if kind == "trained":
                for f in ("io-active", key(pick)):
                    shutil.copy2(fit_dir / f, store)
            exe = pilot if kind == "trained" else stock
            result = build(exe, store, target(s, k), BUDGETS[s][m], path / (m + "-" + kind))
            kinds[kind] = result
            print(i, k, m, kind, result["law"], round(result["process_ns"] / 1e9, 2), flush=True)
        require(core(kinds["trained"]) == core(kinds["original"]), "changed compilation")
        delta = verify_install(*[(path / (m + "-" + a)).read_bytes() for a in ("original", "trained")], pick)
        rows[s][k][m] = {"order": order, "build": kinds, "extra": delta}
        save(output / "builds.json", rows)
    return rows


def images(row):
    return {m + "-" + kind: r["elf"] for m, t in row.items() for kind, r in t["build"].items()}


def order(aliases, lane, name, level):
    rng = Random(f"{SEED}/{lane}/{name}/{level}")
    base = sorted(set(aliases.values()))
    for j in range(N):
        if j % 2 == 0:
            rng.shuffle(base)
        yield base[::-1] if (j + lane) % 2 else base[:]


def validate_inputs(path, first, want):
    study.execute(path, first, want, True)
    for malformed in (b"", b"\3", first[:-1], first + b"\0"):
        bad = subprocess.run([path], input=malformed, check=False, capture_output=True, timeout=45)
        require((bad.returncode, bad.stdout, bad.stderr) == (2, b"", b""), "invalid input accepted")


def measure(root, core, lane):
    os.sched_setaffinity(0, {core})
    require(inputs() == SEQUENCE and lane in (0, 1), "input mismatch")
    rows = read(root / "builds.json")
    cases = {}
    execution = hashlib.sha256()
    for s, names in SUITES.items():
        for k in names:
            aliases = images(rows[s][k])
            paths = {}
            for mode, sha in aliases.items():
                candidate = root / k / mode
                require(digest(candidate) == sha, "modified image")
                paths.setdefault(sha, candidate)
            first, want = next(requests(s, k, "small", lane))
            for p in paths.values():
                validate_inputs(p, first, want)
            cases[k] = {}
            for level in SCHEDULE:
                samples = {sha: [] for sha in paths}
                for group, (payload, expected) in zip(
                    order(aliases, lane, k, level), requests(s, k, level, lane), strict=True
                ):
                    for sha in group:
                        execution.update(sha.encode())
                        samples[sha].append(study.execute(paths[sha], payload, expected, False))
                cases[k][level] = samples
            print(core, s, k, len(paths), "verified", flush=True)
    data = {"cpu": core, "inputs": SEQUENCE, "cases": cases, "order": execution.hexdigest()}
    save(root / f"core-{lane}.json", data)
    return data


def compare(s, rows, traces):
    base = "plain" if s == "library" else "learned"
    by = {base: (base + "-original", base + "-trained")}
    if s == "forward":
        by.update({m: (m + "-original", m + "-trained") for m in ("plain", "wide", "ten")})
        by.update({"vs" + m: (m + "-trained", "learned-trained") for m in ("plain", "wide", "ten")})
    answer = {}
    for label, (left, right) in by.items():
        result = {}
        for size in SCHEDULE:
            cases = {}
            for k in SUITES[s]:
                aliases = images(rows[k])
                pairs = []
                for run in traces:
                    times = run["cases"][k][size]
                    a, b = times[aliases[left]], times[aliases[right]]
                    gain = study.compare({"reference": a, "learned": b}, "reference")
                    lost = study.compare({"reference": b, "learned": a}, "reference")
                    pairs.append(
                        [gain["ratio"], gain["faster"], gain["win"], lost["win"], median(a), median(b)]
                    )
                cases[k] = pairs
            wins = [k for k, ps in cases.items() if all(p[2] for p in ps)]
            losses = [k for k, ps in cases.items() if all(p[3] for p in ps)]
            result[size] = {"wins": wins, "losses": losses, "results": cases}
        answer[label] = result
    return answer


def verify_builds(data, bank, chosen):
    builds = data["builds"]
    expected = sum(48 + BODIES[name][0] for name in METHODS[chosen])
    fit = {r["none"]["program"] for r in data["training"]["builds"].values()}
    require(set(builds) == set(SUITES), "missing class")
    for s, names in SUITES.items():
        require(
            builds[s].keys() == set(names)
            and all(row.keys() == BUDGETS[s].keys() for row in builds[s].values()),
            "missing or extra build",
        )
    setup = {"original": 0, "trained": 0}
    for s, k, m, layout in schedule():
        pair = builds[s][k][m]
        slots = pair["build"]
        require(
            pair["order"] == layout and slots.keys() == set(layout) and pair["extra"] == expected,
            "missing extra views",
        )
        a, b = slots["original"], slots["trained"]
        require(
            core(a) == core(b) and a["elf"] != b["elf"] and a["program"] not in fit,
            "changed body or leaked input",
        )
        require(a["state"] == (bank if m == "learned" else "-"), "different equation history")
        require(int(a["attempts"]) <= BUDGETS[s][m] * int(a["sites"]), "proposal budget")
        if m == "plain":
            require(a["graph"] == a["program"], "invalid ordinary baseline")
        for label, r in slots.items():
            require(
                all(re.fullmatch("[0-9a-f]{64}", r[key]) for key in ("graph", "elf", "program")),
                "invalid identity",
            )
            require(
                0 < int(r["emit_ns"]) and int(r["search_ns"]) + int(r["emit_ns"]) <= r["process_ns"],
                "invalid cost",
            )
            setup[label] += r["process_ns"]
    return setup


def verify_samples(rows, traces):
    require(
        len(traces) == 2
        and traces[0]["cpu"] != traces[1]["cpu"]
        and traces[0]["cases"] != traces[1]["cases"],
        "missing second core",
    )
    n = 0
    for lane, run in enumerate(traces):
        require(
            run["inputs"] == SEQUENCE and set(run["cases"]) == set(sum(SUITES.values(), ())),
            "wrong inputs or programs",
        )
        execution = hashlib.sha256()
        distinct = set()
        for s, names in SUITES.items():
            for k in names:
                aliases = images(rows[s][k])
                require(set(run["cases"][k]) == set(SCHEDULE), "different sizes")
                for level in SCHEDULE:
                    records = run["cases"][k][level]
                    require(records.keys() == set(aliases.values()), "wrong executable")
                    for values in records.values():
                        require(
                            len(values) == N
                            and all(type(t) == int and t > 0 for t in values)
                            and tuple(values) not in distinct,
                            "missing or repeated series",
                        )
                        n += N
                        distinct.add(tuple(values))
                    for group in order(aliases, lane, k, level):
                        for sha in group:
                            execution.update(sha.encode())
        require(run["order"] == execution.hexdigest(), "different timing order")
    return n


def check(data, reference):
    require(
        data["inputs"] == inputs() == SEQUENCE and data["stock"] == forward.REVISION[1],
        "different source or inputs",
    )
    train = data["training"]
    choice = validate_fit(train)
    require(choice != "none", "no gains on training or validation")
    r = reference["training"]
    profile = forward.dual.histories(r, forward.REVISION, "f")["learned"][0]["active"]["equations"]
    builds = data["builds"]
    paid = verify_builds(data, profile, choice)
    for n in SUITES["forward"]:
        known = reference["runs"][0]["rows"][n]["builds"]
        for label, pair in builds["forward"][n].items():
            row = pair["build"]["original"]
            require(
                all(
                    row[k] == str(known[label][k])
                    for k in ("graph", "program", "law", "feature", "attempts", "proof_ops", "state", "elf")
                ),
                "mismatched original program",
            )
    count = verify_samples(builds, data["runs"])
    result = {s: compare(s, rows, data["runs"]) for s, rows in builds.items()}
    metrics = {"library": ("plain", 7), "windows": ("learned", 6), "forward": ("learned", 6)}
    passed = {
        s: len(result[s][m]["large"]["wins"]) >= needed and not result[s][m]["large"]["losses"]
        for s, (m, needed) in metrics.items()
    }
    training_ns = (
        sum(row["process_ns"] for group in train["builds"].values() for row in group.values())
        + train["search_ns"]
    )
    return {
        "choice": choice,
        "setup_ns": check_setup(data["setup"]),
        "training_ns": training_ns,
        "build_ns": paid,
        "runs": count,
        "cores": [r["cpu"] for r in data["runs"]],
        "goals": passed,
        "effects": result,
    }


BUILDER = "31c41d3fe7d0007cea9b777b5c21dfc3f06932393e31333b45754c729f1177ef"
LEAN = "cd77b00bea7c4c221e1b01c61f6c9f554779cb0faf89f96d911ebf04c3308bdb"


def source_files():
    return {n: digest(HERE / n) for n in ("codec.patch", "codec_views.disp", "codec_search.disp")}


def build_tools(work, lean, stock):
    import policies
    import sample

    require(digest(lean) == LEAN and digest(stock) == forward.REVISION[1], "wrong release build")
    parent = work / "builder"
    source = work / "source"
    for dest, name in [(parent, "codec_views.disp"), (source, "codec_search.disp")]:
        frozen.compiler_source(dest, "forward")
        path = dest / "bench/transfer"
        path.mkdir(parents=True)
        shutil.copyfile(HERE / name, path / name)
    subprocess.run(["git", "apply", HERE / "codec.patch"], check=True, cwd=work)
    setup = {"inputs": source_files(), "timing": {}, "programs": {}}
    cost = setup["timing"]
    data = source / "codec"
    data.mkdir()
    for method in BODIES:
        directory = work / method
        directory.mkdir()
        sample.setup(directory, chain_trials.archive(policies.ARCHIVE))
        name = method + "_tree"
        args = [
            stock,
            "opt",
            "--recursive",
            "--target=lib/frontend/program.disp:Program." + name,
            "--state-dir=" + str(directory),
            "--out=" + str(data / (name + ".code")),
        ]
        messages, cost[method] = invoke(args, source)
        require(len(messages) == 1, "invalid log")
        setup["programs"][method] = messages[0]
        for key, suffix in zip(BODIES[method][1:], ["", ".constants"], strict=True):
            require(digest(data / (name + ".code" + suffix)) == key, "different code or table")
    builder, tool, judge = [work / p for p in ("compiler", "optimizer", "select")]
    _, cost["builder"] = invoke([lean, "self-build", "-o", builder], parent, 1800)
    require(digest(builder) == BUILDER, "different checked installer")
    lines, cost["packing"] = invoke([builder, "self-build", "--with-optimizer", "-o", tool], source, 1800)
    require(
        lines[:2] == ["checked Program.encode_tree", "checked Program.decode_tree"] and digest(tool) == OPT,
        "unconfirmed or different compiler",
    )
    _, cost["judge"] = invoke(
        [
            lean,
            "build",
            "--raw",
            "--allow-all-io",
            "--target=x86-elf",
            "-o",
            judge,
            "bench/transfer/codec_search.disp",
        ],
        source,
    )
    require(digest(judge) == JUDGE, "wrong selector")
    save(work / "setup.json", setup)
    return tool, judge


def check_setup(entry):
    require(
        entry["inputs"] == source_files() and entry["programs"].keys() == BODIES.keys(),
        "different installation",
    )
    for name, log in entry["programs"].items():
        details = fields(log)
        require(
            log.startswith("solved Program." + name + "_tree ")
            and details["policy"] == "*BOIEAL/X"
            and details["choices"] == "BX",
            "different policy",
        )
        require(
            details["body"] == body_id(name) and 0 < int(details["search_ns"]) <= entry["timing"][name],
            "wrong codec candidate",
        )
    costs = entry["timing"]
    require(
        costs.keys() == {"builder", "packing", "judge", "encode", "decode"}
        and all(type(t) == int and t > 0 for t in costs.values()),
        "incomplete preparation cost",
    )
    return sum(costs.values())


def body_id(name):
    return {
        "encode": "1dc415c0744812f33f1af70415945a9678c072a37c1b2a7166e36d3ccd30a9dc",
        "decode": "81d597fc8e331c91f9d14323881d15c9d471569d192f25a45babe820430e751c",
    }[name]


def pack(setup, training, root, reference, out):
    data = {
        "inputs": SEQUENCE,
        "stock": forward.REVISION[1],
        "setup": setup,
        "training": training,
        "builds": read(root / "builds.json"),
        "runs": [read(root / f"core-{i}.json") for i in range(2)],
    }
    result = check(data, reference)
    with out.open("xb") as f:
        f.write(gzip.compress(json.dumps(data, separators=(",", ":")).encode(), mtime=0))
    return result


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--run", type=Path)
    p.add_argument("--stock", type=Path)
    p.add_argument("--lean", type=Path)
    p.add_argument("--cpu", type=int, nargs=2)
    p.add_argument("--reference", type=Path, default=forward.ARCHIVE)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    args = p.parse_args()
    baseline = chain_trials.archive(args.reference)
    if args.run:
        if not (
            args.stock and args.lean and args.cpu and len(set(args.cpu)) == 2 and args.archive != ARCHIVE
        ):
            p.error("need --stock, --lean, --cpu A B, --archive NEW")
        work = args.run.resolve()
        work.mkdir(parents=True)
        os.sched_setaffinity(0, {args.cpu[0]})
        stock = args.stock.resolve()
        pilot, judge = build_tools(work, args.lean.resolve(), stock)
        setup = read(work / "setup.json")
        check_setup(setup)
        folder = work / "fit"
        ledger = work / "equations"
        ledger.mkdir()
        for path, contents in forward.dual.histories(baseline["training"], forward.REVISION, "f")["learned"][
            1
        ].items():
            (ledger / path).write_bytes(contents)
        training = fit(folder, pilot, judge)
        if validate_fit(training) == "none":
            print("No validated choice. Original retained.")
            return
        save(folder / "trained.json", training)
        root = work / "programs"
        assemble(root, stock, pilot, folder, ledger)
        for i, cpu in enumerate(args.cpu):
            measure(root, cpu, i)
        report = pack(setup, training, root, baseline, args.archive)
    else:
        report = check(chain_trials.archive(args.archive), baseline)
    print(report["choice"], report["runs"], report["goals"])
    for s, group in report["effects"].items():
        for name, metrics in group.items():
            print(s, name, [(k, len(r["wins"]), len(r["losses"])) for k, r in metrics.items()])


if __name__ == "__main__":
    main()
