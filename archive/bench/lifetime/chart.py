"""Verify the data embedded in the offline chart. Use --refresh to regenerate the data block."""

import argparse
import json

import audit
import row_order
from measure import HERE, METHODS, NATIVE_REPEATS, read, require, sha


def series(records, cases, passes=0):
    methods = {}
    for name in METHODS:
        load, solve, check, serve, store, reopen = audit.costs(records[name], cases, name)
        times = [
            sum(r["command_ns"] for key in cases for r in audit.rows(records[f"native-{i}"], key, name))
            for i in range(passes)
        ]
        methods[name] = {
            "parts": [serve, solve + check, load + store + reopen],
            "ms": [round(n / 1e6, 3) for n in times],
        }
    jobs = [job for group in cases.values() for job in group]
    return {"methods": methods, "count": [len(jobs), sum(len(j.sizes) for j in jobs)]}


def results():
    records = read(audit.EVIDENCE)
    cases = audit.verify(records)
    groups = {"all": cases, **{k: {k: jobs} for k, jobs in cases.items()}}
    windows = {k: series(records, js, NATIVE_REPEATS) for k, js in groups.items()}
    keep = audit.rows(records["agent"], "change", "agent")[1:]
    forks = [keep]
    for k in ("proposal", "prediction", "updater", "undo"):
        forks.append(audit.rows(records["after-0"], "change", k))
    chart = {
        "series": windows,
        "forks": [
            [audit.steps(xs), sum(x["action"] != y["action"] for x, y in zip(xs, keep, strict=True))]
            for xs in forks
        ],
        "joint": [
            audit.steps(audit.rows(records["interaction"], "interaction", k))
            for k in ("incumbent", "proposal", "prediction", "joint")
        ],
        "archive": sha(audit.EVIDENCE.read_bytes()),
    }
    if row_order.ARCHIVE.exists():
        extra = read(row_order.ARCHIVE)
        groups = row_order.workloads()
        manifest = {
            "inputs": row_order.fingerprint(groups),
            "source": sha((HERE / "row_order.py").read_bytes()),
        }
        require(manifest["inputs"] == row_order.PLAN and extra["manifest"] == manifest, "wrong order study")
        row_order.verify(extra["records"], groups)
        chart["sensitivity"] = sha(row_order.ARCHIVE.read_bytes())
        for part in ("mixed", "grouped"):
            windows[part] = series(
                extra["records"], {k: js for k, js in groups.items() if k.startswith(part)}
            )
    return chart


if __name__ == "__main__":
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("--refresh", action="store_true")
    args = cli.parse_args()
    page = HERE / "report/index.html"
    before, separator, rest = page.read_text().partition("const result=")
    original, end, after = rest.partition(";\n")
    require(separator and end, "missing chart data")
    data = results()
    if args.refresh:
        page.write_text(before + separator + json.dumps(data, separators=(",", ":")) + end + after)
    else:
        require(json.loads(original) == data, "chart differs from raw receipts")
    print("Checked", ", ".join(data["series"]))
