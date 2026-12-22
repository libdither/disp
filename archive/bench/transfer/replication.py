#!/usr/bin/env python
"""Compare a new build and timing run with the published measurements, using the same tasks."""

import argparse
import gzip
import json
from pathlib import Path

import audit
from study import require

ARCHIVE = audit.RESULTS / "replication.json.gz"


def compress(data):
    text = json.dumps(data, sort_keys=True, separators=(",", ":"))
    require("/tmp/" not in text and "/home/" not in text, "unredacted path in results")
    return gzip.compress(text.encode(), mtime=0)


def compare(original, repeat, labels=audit.BATCHES):
    """Require the same experiment. Different outputs of the learner are legitimate results."""
    for label in labels:
        a, b = original[label], repeat[label]
        for field in ("sources", "limits", "seed", "pairs", "timeout_ms"):
            require(a[field] == b[field], f"{label} changed {field}")
        old, new = a["freeze"], b["freeze"]
        require(old["version"] == new["version"], f"{label} changed compiler or training")
        require(
            [x["program"] for x in old["examples"]] == [x["program"] for x in new["examples"]],
            f"{label} changed examples",
        )
        require(old["active"]["equations"] != new["active"]["equations"], f"{label} reused the history")
        for name, row in a["cases"].items():
            other = b["cases"][name]
            require(row.get("alias_of") == other.get("alias_of"), f"{label} changed alias")
            for key in ("program", "elf"):
                require(
                    row["builds"]["plain"].get(key) == other["builds"]["plain"].get(key),
                    f"{label}/{name} changed baseline",
                )
            if "samples" in row and "samples" in other:
                require(row["samples"] != other["samples"], f"{label}/{name} reused timing records")
        for (name, before), (_, after) in zip(audit.cohorts(label, a), audit.cohorts(label, b), strict=True):
            yield name, before, after


def identity(before, after):
    names = [n for n, row in before["cases"].items() if "alias_of" not in row]
    changed = []
    for name in names:
        a, b = (r["cases"][name]["builds"]["learned"] for r in (before, after))
        if "error" in a or "error" in b or a["elf"] != b["elf"]:
            changed.append(name)
    return len(names), changed


def overlap(before, after, ref, metric):
    a, b = (set(audit.score(r, ref, metric)[0]) for r in (before, after))
    return a, b, a & b


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    audit.add_runs(parser)
    parser.add_argument("--save", type=Path, help="save the complete audited run to a new .json.gz file")
    args = parser.parse_args()
    if args.save and not isinstance(args.runs, list):
        parser.error("--save requires --runs")
    if args.runs is None and not ARCHIVE.exists():
        parser.error("specify a new experiment with --runs or --archive")
    if isinstance(args.runs, list):
        data = {k: audit.record(k, args.runs) for k in audit.BATCHES + audit.CONTROLS}
    else:
        data = args.runs if args.runs is not None else audit.archive(ARCHIVE)
    baseline = dict(audit.reports())
    trial = dict(audit.reports(runs=data))
    comparisons = list(compare(baseline, trial))
    for label, a, b in comparisons:
        count, changed = identity(a, b)
        print(label, f"{count - len(changed)}/{count} identical learned executables", " ".join(changed))
        for metric in ("ticks", "wall_ns"):
            for ref in ("cold", "four"):
                first, second, both = overlap(a, b, ref, metric)
                print(
                    " ",
                    metric,
                    ref,
                    f"{len(first)} then {len(second)}, {len(both)} in both",
                    "changed wins",
                    " ".join(sorted(first ^ second)) or "none",
                )
    if args.save:
        contents = compress(data)
        require(json.loads(gzip.decompress(contents)) == data, "result changed during compression")
        with args.save.open("xb") as stream:
            stream.write(contents)


if __name__ == "__main__":
    main()
