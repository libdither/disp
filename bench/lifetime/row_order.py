"""Hold the service rows fixed and change how informative the first row is.

This is a sensitivity analysis motivated by the first study. Keep the exact runner,
limits and all 24 initial programs. Start each episode from its own initial image.
Measure each call, including on the reordered lists. The unit is reference steps.
"""

import argparse
from dataclasses import replace
from pathlib import Path
from random import Random

import audit
from episodes import IMAGES, chain, development, encode, exam, interaction, make, passes
from measure import (
    HERE,
    IMAGE,
    METHODS,
    describe,
    dump,
    lane,
    plan,
    read,
    require,
    sha,
    write,
)

ARCHIVE = HERE / "row-order.json.gz"
PLAN = "607fa587496acf59224be6ca432c449206c646eb0b6065c944f703a6bedfc083"


def items(xs):
    while xs:
        row, xs = xs
        yield row


def group(job):
    """Group by the two actual predicate outcomes. Alternate ascending and descending."""
    if job.training:
        return job
    _, (_, (paths, _)) = audit.decode(job.public, len(job.public))

    def flags(row):
        return tuple(passes(code, col[not job.key]) for code, col in zip(paths, row, strict=True))

    calls = []
    for i, (xs, wanted) in enumerate(items(audit.decode(job.private, len(job.private)))):
        rows = sorted(items(xs), key=flags, reverse=bool(i % 2))
        kept = chain([x for x in rows if all(flags(x))])
        require(kept == wanted, "a reordering changed the required output")
        require(flags(rows[0]) == (bool(i % 2),) * 2, "missing endpoint")
        calls.append((chain(rows), kept))
    return replace(job, private=encode(chain(calls)))


def episode(k, first):
    jobs = []
    prefs = (first, first)

    def add(phase, key, flip=False, practice=False):
        tag = f"row-order-v1/{k}/{len(jobs)}"
        job = make(tag, phase, key, flip, prefs, practice=practice, heavy=not practice)
        jobs.append(job)

    add("practice", first, practice=True)
    for flip in (False, True):
        add("share", not first, flip)
    prefs = (first, not first)
    for key in (first, not first):
        add("practice", key, practice=True)
    cells = [(x, y) for x in (False, True) for y in (False, True)]
    Random(93115 + k).shuffle(cells)
    for key, flip in cells:
        add("split", key, flip)
    return jobs


def workloads():
    out = {}
    prior = {job.packet for js in exam().values() for job in js}
    prior.update(job.packet for job in development() + interaction())
    public = set()
    for k, first in enumerate((True, False)):
        jobs = episode(k, first)
        for j in jobs:
            require(j.public not in public, "public request repeated")
            public.add(j.public)
        out[f"mixed-{k}"] = jobs
        out[f"grouped-{k}"] = list(map(group, jobs))
    require(not prior.intersection(j.packet for js in out.values() for j in js), "old request")
    return out


def fingerprint(groups):
    return sha(dump({k: list(map(describe, js)) for k, js in groups.items()}))


def verify(records, groups):
    require(set(records) == {*METHODS, "repeat", "native"}, "incomplete set")
    machine = {"binary": IMAGE, "protocol": sha(dump(plan()))}
    cache = {"machine": machine}
    audit.verify_record(cache, records["native"], groups, IMAGES, 0)
    audit.verify_record(cache, records["repeat"], groups, {"agent": IMAGES["agent"]})
    scores = {}
    for m in METHODS:
        audit.verify_record(cache, records[m], groups, {m: IMAGES[m]})
        parts = []
        for prefix in ("mixed-", "grouped-"):
            cases = {k: jobs for k, jobs in groups.items() if k.startswith(prefix)}
            parts.append(audit.costs(records[m], cases, m))
        require(parts[0][:3] + parts[0][4:] == parts[1][:3] + parts[1][4:], "non-service drift")
        scores[m] = tuple(map(sum, parts))
    for m in sorted(scores, key=lambda name: scores[name]):
        print(f"{m:16}", *(f"{n:10,}" for n in scores[m]))
    print(
        "Rows mixed, then grouped. Calls per method and order:",
        sum(len(j.sizes) for k, js in groups.items() if k.startswith("mixed") for j in js),
    )


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--archive", type=Path, default=ARCHIVE)
    p.add_argument("--measure", type=Path, help="checked executable")
    p.add_argument("--part", default="0/1")
    p.add_argument("--work", type=Path, help="measure into this directory or pack it after measurement")
    a = p.parse_args()
    groups = workloads()
    require(fingerprint(groups) == PLAN, "different requests")
    manifest = {"inputs": PLAN, "source": sha(Path(__file__).read_bytes())}
    if a.measure:
        i, n = map(int, a.part.split("/"))
        require(a.work and 0 <= i < n <= len(METHODS), "missing work directory or bad partition")
        exe = a.measure.resolve()
        for name in ("native", *METHODS, "repeat")[i::n]:
            native = name == "native"
            key = "agent" if name == "repeat" else name
            states = IMAGES if native else {key: IMAGES[key]}
            lane(exe, a.work / f"{name}.json", "native" if native else "reference", groups, states)
    elif a.work:
        require(not list(a.work.glob("*.partial")), "interrupted trial")
        records = {f.stem: read(f) for f in a.work.glob("*.json")}
        verify(records, groups)
        write(a.archive, {"manifest": manifest, "records": records})
    else:
        saved = read(a.archive)
        require(saved["manifest"] == manifest, "changed study")
        verify(saved["records"], groups)


if __name__ == "__main__":
    main()
