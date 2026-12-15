"""Check archived receipts without invoking the optimizer. Replay uses measure.py."""

from __future__ import annotations

import argparse
from pathlib import Path
from random import Random
from statistics import median

from episodes import IMAGES, F, T, encode, exam, fixed, pair, passes
from measure import (
    CAP,
    DEADLINE,
    HERE,
    IMAGE,
    LIMIT,
    METHODS,
    NATIVE_REPEATS,
    dump,
    interventions,
    plan,
    plug,
    read,
    require,
    sha,
    split_image,
    write,
)

EVIDENCE = HERE / "results.json.gz"


def decode(wire, cap=CAP):
    require(0 < len(wire) <= cap, "size")
    tree = []
    for code in reversed(wire):
        require(code <= 2 and code <= len(tree), "invalid code")
        tree.append(tuple(tree.pop() for _ in range(code)) if code else T)
    require(len(tree) == 1, "extra data")
    return tree[0]


def rule(tree, x, y):
    if tree == T or tree == F:
        return tree == T
    if len(tree) == 1:
        return rule(tree[0][int(not y)], x, y)
    return rule(tree[int(not x)], x, y)


def truth(wire):
    tree = decode(wire)
    return tuple(rule(tree, x, y) for x in (True, False) for y in (True, False))


def decision(wire, job):
    p = decode(wire)
    if p == T:
        return "source"
    if p == (T, T):
        return "sample"
    if len(p) == 1:
        first = rule(p[0], job.key, job.flip)
    else:
        first = rule(p[0], job.key, job.flip) or rule(p[1][0], job.key, job.flip)
    return "left" if first else "right"


def successor(wire, job):
    """Derive the next image from the public rows using four-entry truth tables."""
    if not job.training or wire[0] != 2 or wire == IMAGES["sample"]:
        return wire
    offer, rank, schedule, generate, edit = map(decode, split_image(wire))
    key = job.key
    if not rule(schedule, key, job.hot):
        return wire
    _, (_, (paths, (_, rows))) = decode(job.public, cap=len(job.public))

    def preference(channel):
        cells = rows
        delta = 0
        while cells:
            row, cells = cells
            delta += passes(paths[0], row[0][not channel]) - passes(paths[1], row[1][not channel])
        return delta < 0 if delta else None

    main = preference(key)
    if main is None:
        return wire
    other = preference(not key) if rule(generate, key, job.hot) else None
    targets = {x for x in (True, False) if rule(edit, key, x)}
    proposals = predictions = routes = 0
    for i, (x, y) in enumerate(((True, True), (True, False), (False, True), (False, False))):
        local = x in targets
        proposal = not local and rule(offer, x, y)
        prediction = (main != y) if local else rule(rank, x, y)
        route = (x == y or main == other) if local and other is not None else rule(edit, x, y)
        proposals |= proposal << i
        predictions |= prediction << i
        routes |= route << i
    return encode(pair(fixed(proposals)[0], fixed(predictions)[0], schedule, generate, fixed(routes)[0]))


def parts(r, job):
    work = r["steps"]
    n = len(job.sizes)
    return (work[0], work[1], work[2], sum(work[3 : 3 + n]), work[3 + n], sum(work[4 + n :]))


def consistent(cache, key, value):
    require(cache.setdefault(key, value) == value, f"conflicting {key[0]} receipts")


def verify_record(cache, record, episodes, states, rep=None):
    mode = "reference" if rep is None else "native"
    require(record["machine"] == cache["machine"], "changed machine")
    require(record["mode"] == mode and record["repeat"] == (rep or 0), "mode or repeat")
    require({k: v.hex() for k, v in states.items()} == record["start"], "initial images")
    require(set(record["streams"]) == set(episodes), "missing stream")
    total = 0
    for key, jobs in episodes.items():
        images = states.copy()
        for i, (job, (order, items)) in enumerate(zip(jobs, record["streams"][key], strict=True)):
            expected = list(states)
            Random(f"pair/{(rep or 0) // 2}/{key}/{i}").shuffle(expected)
            if (rep or 0) % 2:
                expected.reverse()
            require(order == expected and set(items) == set(states), "paired trial order")
            for k, r in items.items():
                cost = r["command_ns"]
                require(type(cost) is int and 0 < cost <= DEADLINE[mode] * 10**9, "deadline")
                total += cost
                old = images[k]
                new = images[k] = bytes.fromhex(r["state"])
                decode(new)
                changed = old != new
                require(r["action"] == decision(old, job), "wrong action or premature use of new code")
                require(new == successor(old, job), "successor differs from public evidence")
                if mode == "native":
                    require("steps" not in r, "native steps")
                    continue
                names = ["load", "solve", "check"] + ["run"] * len(job.sizes) + ["store"]
                if changed:
                    names.append("reopen")
                for phase, steps in zip(names, r["steps"], strict=True):
                    require(type(steps) is int and 0 < steps <= 1 << LIMIT[phase], "step cap")
                load, solve, check, _, store, reopen = parts(r, job)
                consistent(cache, ("read", old), load)
                consistent(cache, ("solve", old, job.public), solve)
                consistent(cache, ("store", old, new), store)
                consistent(
                    cache,
                    ("judge", job.packet, r["action"]),
                    (check, r["steps"][3 : 3 + len(job.sizes)]),
                )
                if changed:
                    consistent(cache, ("read", new), reopen)
    require(record["commands_ns"] == total and record["harness_ns"] >= 0, "command accounting")
    require(0 < record["max_rss_kib"] <= 3 * 1024 * 1024, "peak memory")


def rows(record, key, method):
    return [items[method] for _, items in record["streams"][key]]


def steps(items):
    return sum(sum(row["steps"]) for row in items)


def verify(data):
    protocol = read(HERE / "protocol.json")
    require(protocol == plan(), "protocol or source change")
    checked = {"machine": {"protocol": sha(dump(protocol)), "binary": IMAGE}}
    cases = exam()
    for key in METHODS:
        verify_record(checked, data[key], cases, {key: IMAGES[key]})
    verify_record(checked, data["repeat"], cases, {"agent": IMAGES["agent"]})
    native = [f"native-{i}" for i in range(NATIVE_REPEATS)]
    for i, name in enumerate(native):
        verify_record(checked, data[name], cases, IMAGES, i)
    extra = []
    for name, streams, starts in interventions(data["agent"]):
        extra.append(name)
        verify_record(checked, data[name], streams, starts)
    require(set(data) == {*METHODS, "repeat", *native, *extra}, "trial inventory")

    # Restore just the updater before the second practice event.
    agent = rows(data["agent"], "change", "agent")
    altered = rows(data["after-0"], "change", "updater")
    p = IMAGES["agent"]
    q, r = [bytes.fromhex(x["state"]) for x in agent[:2]]
    require(truth(split_image(p)[4]) != truth(split_image(q)[4]), "no updater change")
    require(q != r and agent[1]["action"] == altered[0]["action"], "second update not isolated")
    require(r.hex() != altered[0]["state"], "updater had no effect")
    require(
        any(a["action"] != b["action"] for a, b in zip(agent[2:], altered[1:], strict=True)),
        "changed code never influenced later work",
    )

    for key, jobs in cases.items():
        a = rows(data["agent"], key, "agent")
        b = rows(data["repeat"], key, "agent")
        require(steps(a) == steps(b), "replication")
        # Isolate the cost of the forecast gate on these episodes.
        always = rows(data["always-practice"], key, "always-practice")
        for x, y in zip(a, always, strict=True):
            constant = plug(bytes.fromhex(x["state"]), IMAGES["always-practice"], [2])
            require(constant.hex() == y["state"] and x["action"] == y["action"], "schedule changed policy")
        for method in METHODS:
            source = rows(data[method], key, method)
            for rep in native:
                direct = rows(data[rep], key, method)
                require(
                    all(
                        (x["action"], x["state"]) == (y["action"], y["state"])
                        for x, y in zip(source, direct, strict=True)
                    ),
                    "native disagreement",
                )
        if key in ("change", "reverse"):
            quiet = [row["state"] for job, row in zip(jobs, a) if job.phase in ("quiet", "return")]
            require(len(quiet) == 10 and len(set(quiet)) == 1, "failed retention")
    return cases


def costs(record, cases, method):
    return [
        sum(col)
        for col in zip(
            *(
                parts(row, job)
                for key, jobs in cases.items()
                for row, job in zip(rows(record, key, method), jobs, strict=True)
            )
        )
    ]


def native_times(data, method):
    return [
        sum(
            items[method]["command_ns"]
            for group in data[f"native-{i}"]["streams"].values()
            for _, items in group
        )
        for i in range(NATIVE_REPEATS)
    ]


def first_row(data, cases):
    """Uniform resampling keeps the distribution of observed calls within each public request."""
    from fractions import Fraction

    savings = []
    for key, jobs in cases.items():
        learn = rows(data["agent"], key, "agent")
        sample = rows(data["sample"], key, "sample")
        for job, a, b in zip(jobs, learn, sample, strict=True):
            uses = range(3, 3 + len(job.sizes))
            savings.append([b["steps"][i] - a["steps"][i] for i in uses])
    total = [x for batch in savings for x in batch]
    learner = sum(costs(data["agent"], cases, "agent"))
    extra = learner - sum(costs(data["sample"], cases, "sample")) + sum(total)
    averages = [Fraction(sum(batch), len(batch)) for batch in savings]
    bound = sum((32 if gain > 0 else 1) * gain for gain in averages)
    print("\nLearner against inspecting the first row")
    print("Cheaper calls", sum(x > 0 for x in total), "of", len(total))
    print("Measured service saving", sum(total), "other additional work", extra)
    print("Modeled saving at 32 uses per job", round(32 * sum(averages)))
    print("Best expected saving at 1–32 uses with the same within-job mix", round(bound))


def table(data, cases):
    print("Reference steps, then median of six native stream totals in ms")
    print(f"{'method':16}", *(f"{k:>10}" for k in (*cases, "total", "native")))
    ref = {m: [steps(rows(data[m], k, m)) for k in cases] for m in METHODS}
    for m in sorted(ref, key=lambda k: sum(ref[k])):
        print(
            f"{m:16}",
            *(f"{n:10,}" for n in (*ref[m], sum(ref[m]))),
            f"{median(native_times(data, m)) / 1e6:10.2f}",
        )
    print("\nLoad, solve, check, serve, store, reopen")
    for m in METHODS:
        charges = costs(data[m], cases, m)
        require(sum(charges) == sum(ref[m]), "phase accounting")
        print(f"{m:16}", *(f"{n:10,}" for n in charges))

    first_row(data, cases)
    print("\nExtra audits. Positive differences mean the edit we removed helped.")
    anchor = rows(data["agent"], "change", "agent")
    for name, _, states in interventions(data["agent"]):
        if name == "interaction":
            print(name, {m: steps(rows(data[name], name, m)) for m in states})
        else:
            i = int(name.split("-")[1])
            baseline = steps(anchor[i + 1 :])
            print(
                "after request",
                i + 1,
                "remaining",
                baseline,
                {m: steps(rows(data[name], "change", m)) - baseline for m in states},
            )

    print("\nIndependent evaluation expense. Wall seconds are never added to steps.")
    for label, keys in (
        ("reference", METHODS),
        ("native", [f"native-{i}" for i in range(NATIVE_REPEATS)]),
        ("replay", ["repeat"]),
        ("edits", [k for k in data if k == "interaction" or k.startswith("after-")]),
    ):
        group = [data[k] for k in keys]
        n = sum(len(items) for x in group for s in x["streams"].values() for _, items in s)
        seconds = sum(x["commands_ns"] for x in group) / 1e9
        rest = sum(x["harness_ns"] for x in group) / 1e9
        rss = max(x["max_rss_kib"] for x in group)
        print(
            f"{label:10} {n:5} calls, {seconds:10.3f}s commands, {rest:6.3f}s driver, {rss:,} KiB peak child"
        )


def compare_record(original, fresh, name):
    # Ignore host timing and require every step, call, decision and image.
    for field in ("machine", "mode", "repeat", "start"):
        require(fresh[field] == original[field], field)

    def outcomes(record):
        return {
            k: [
                (order, {m: (r["action"], r["state"], r.get("steps")) for m, r in items.items()})
                for order, items in seq
            ]
            for k, seq in record["streams"].items()
        }

    require(outcomes(original) == outcomes(fresh), f"different computation in {name}")


def compare(data, path):
    fresh = read(path)
    if path.suffix == ".gz":
        verify(fresh)
        for name, record in fresh.items():
            compare_record(data[name], record, name)
    else:
        compare_record(data[path.stem], fresh, path.stem)


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--pack", type=Path, help="check a complete run and write a new archive")
    cli.add_argument("--archive", type=Path, default=EVIDENCE)
    cli.add_argument("--compare", type=Path, nargs="+", help="compare one or more fresh record files")
    args = cli.parse_args()
    if args.pack:
        require(not list(args.pack.glob("*.partial")), "incomplete measurement")
        data = {p.stem: read(p) for p in args.pack.glob("*.json")}
    else:
        data = read(args.archive)
    cases = verify(data)
    table(data, cases)
    for path in args.compare or ():
        compare(data, path)
        print("Matched", path.name)
    if args.pack:
        write(args.archive, data)
    print(sha(args.archive.read_bytes()), args.archive.name)
