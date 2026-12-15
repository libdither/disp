#!/usr/bin/env python
"""Send only source and kernel evidence back to the earlier, frozen verifier.

The new optimizer records every successful installation in the three new
cohorts. The same verifier used for the earlier twelve programs rebuilds
each executable without any training ledger or equation search.
"""

import argparse
from pathlib import Path

import audit
import chain_trials
import dual_trials as dual
import forward_trials as forward
import index_trials as index
import replication
import study
import witness
from study import HERE, read, require

ARCHIVE = HERE / "results/portable.json.gz"
OBSERVER = "c76e71af92d9db6dddcce08a62b393806a2e61d928502ebe4970c46c89fd65b8"
CORPUS = {
    "indexing": "8aff42f322e9370206c0f925bf2f5203a502b564fabf990472661e7c3b1f75a6",
    "dual": "64d1612f5e75c6bd8986639221bb15ac2d4d16ee0f3dcf894699ecbb384d08fc",
    "forward": "131d315dc0fbb49d11923dd3d96fd4bc0562279ff8ef59766e36f71a8321ff69"
}
SUITES = {m.SUITE: m for m in (index, dual, forward)}


def reference(builds):
    return {
        "cases": {
            name: {"builds": {"learned": r}} for name, r in builds.items() if r["graph"] != r["program"]
        }
    }


def selected(data, suite):
    rows = data["runs"][0]["rows"] if suite == forward.SUITE else data["replayed"][suite]
    return reference(
        {name: (r["builds"] if suite == forward.SUITE else r)["learned"] for name, r in rows.items()}
    )


def corpus(data):
    return audit.sha(b"".join(witness.decode(r) for _, r in sorted(data["cases"].items())))


def collect(exe, work, history, suite, ref):
    work.mkdir(parents=True)
    files = dual.histories(history, forward.REVISION, "f")["learned"][1]
    results = witness.record(exe, work, ref, suite=suite, observer=OBSERVER, files=files)
    print(suite, "proofs", corpus(results), flush=True)
    study.save(work / "proofs.json", results)
    return results


def check(records, measured):
    require(records.keys() == SUITES.keys(), "incomplete corpus")
    result = {}
    for suite, module in SUITES.items():
        data = records[suite]
        ref = selected(measured, suite)
        require(ref["cases"].keys() <= {c.name for c in module.subjects()}, "unknown source")
        result[suite] = witness.check(data, ref, OBSERVER, CORPUS[suite])
    return result


def replay(program, work, suite, records, ref):
    witness.verify(program, work, ref, records, suite=suite, observer=OBSERVER, corpus=CORPUS[suite])


def pack(inputs, measured, out):
    records = {k: read(p / "proofs.json") for k, p in inputs.items()}
    check(records, measured)
    with out.open("xb") as f:
        f.write(replication.compress(records))
    require(chain_trials.archive(out) == records, "changed proofs")
    return records


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("work", type=Path)
    p.add_argument("--index", type=Path, default=index.ARCHIVE)
    p.add_argument("--dual", type=Path, default=dual.ARCHIVE)
    p.add_argument("--forward", type=Path, default=forward.ARCHIVE)
    p.add_argument("--compiler", type=Path)
    p.add_argument("--record", action="store_true")
    p.add_argument("--negative", action="store_true")
    p.add_argument("--audit", action="store_true")
    a = p.parse_args()
    data = chain_trials.archive(a.forward)
    forward.check(data, forward.previous(a.index, a.dual))
    root = a.work.resolve()
    if a.record:
        require(a.compiler, "supply --compiler")
        exe = witness.recorder(root / "source", a.compiler.resolve(), "forward")
        inputs = {k: root / k for k in SUITES}
        for name, folder in inputs.items():
            collect(exe, folder, data["training"], name, selected(data, name))
        records = pack(inputs, data, root / ARCHIVE.name)
    else:
        records = chain_trials.archive(ARCHIVE)
    for name, rows in check(records, data).items():
        print(
            name,
            len(rows),
            "programs",
            sum(r["steps"] for r in rows.values()),
            "steps",
            sum(r["obligations"] for r in rows.values()),
            "proofs",
        )
    if a.audit:
        return
    require(a.compiler, "supply --compiler")
    checker = witness.build(root / "checker", a.compiler.resolve())
    for name in SUITES:
        replay(checker, root / "verified" / name, name, records[name], selected(data, name))
    if a.negative:
        witness.attacks(
            checker,
            root / "corrupted",
            records[dual.SUITE],
            selected(data, dual.SUITE),
            suite=dual.SUITE,
            subject="calendar",
            other="playlist",
        )


if __name__ == "__main__":
    main()
