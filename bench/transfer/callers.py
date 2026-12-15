#!/usr/bin/env python
"""Exploratory coverage of unchanged library callers, including unsupported subjects.

Take every module in the base tree under lib whose non-test source is
unchanged. Select named top-level definitions with f(g(... anywhere
in the body, where g is the name of any exported recursive definition.
This is a lexical sample. It can include homonyms, proofs, code generators,
or effects, and can miss calls written using bindings or methods.

Freeze the set before running the compiler. Compare the empty store to
the existing eight examples, one proposal per site, with no benchmark
inputs. Report all failures, distinct extracted graphs and the overlap
with earlier cases. A graph difference alone earns no speedup credit.
"""

import argparse
import gzip
import hashlib
import json
import re
import shutil
from collections import Counter
from pathlib import Path

import audit
import frozen as measured_sources
import inventory
import replication
import study
from study import ROOT, digest, require

BASE = measured_sources.BASE
MANIFEST = "f17d8c2898affa0e942e88f3cdbbf0aad59a4a7ea2a3fddd150ffc5a1698face"
ARCHIVE = audit.RESULTS / "callers.json.gz"
CURRENT = audit.RESULTS / "callers-repeat.json.gz"
CURRENT_MANIFEST = "369d16d5566ef96b55ab1e6f4f9c28aa209651abc7b93a0227f6dd34f1543856"
DEFINITION = re.compile(r"^(?:raw )?(rec )?(\w+)[ \t]*(:[^\n]*(?:\n\t[^\n]*)*)", re.MULTILINE)
IGNORE = re.compile(r'"(?:[^"\\]|\\.)*"|//[^\n]*')
NESTED = re.compile(r"\b\w+\(\s*(\w+)\(")


def unchanged(root=ROOT):
    files = {}
    tree = measured_sources.original_index()
    for line in tree.splitlines():
        entry, path = line.split("\t")
        if path.endswith(".disp") and not path.endswith(".test.disp"):
            data = (root / path).read_bytes()
            blob = hashlib.sha1(f"blob {len(data)}\0".encode() + data).hexdigest()
            if entry.split()[-1] == blob:
                files[path] = audit.sha(data)
    return files


def subjects(files, root=ROOT):
    require(audit.sha(json.dumps(files, sort_keys=True).encode()) == MANIFEST, "different source manifest")
    names = set()
    calls = {}
    for path, checksum in sorted(files.items()):
        require(digest(root / path) == checksum, f"changed module {path}")
        text = IGNORE.sub(" ", (root / path).read_text())
        for recursive, name, body in DEFINITION.findall(text):
            if recursive:
                names.add(name)
            _, _, rhs = body.partition(":=")
            inner = set(NESTED.findall(rhs))
            if inner:
                spec = f"{path}:{name}"
                require(spec not in calls, "ambiguous definition")
                calls[spec] = inner
    return {spec: files[spec.split(":")[0]] for spec, inner in calls.items() if inner & names}


def current_sources(root=ROOT):
    # Hold the list of names fixed even where the module has changed.
    sources = {key: digest(root / key.split(":")[0]) for key in read()["sources"]}
    require(
        audit.sha(json.dumps(sources, sort_keys=True).encode()) == CURRENT_MANIFEST,
        "different repeat sources",
    )
    return sources


def collect(directory, compiler, report, jobs, current=False):
    files = read()["files"] if current else unchanged()
    inputs = current_sources() if current else subjects(files)
    directory.mkdir(parents=True)
    study.save(directory / "manifest.json", {"files": files, "targets": inputs})
    frozen = report["freeze"]
    shutil.copy2(compiler, directory / "disp")
    if current:
        import chain_trials

        frozen = dict(frozen, version=study.version(directory))
        chain_trials.expect(frozen, chain_trials.HELPERS)
    store = directory / "store"
    store.mkdir()
    for key, data in audit.ledger(frozen).items():
        (store / key).write_bytes(data)
    study.save(directory / "freeze.json", frozen)
    require(study.verify(directory) == frozen, "wrong history")
    lines, _ = study.optimize(directory, store, ["--info"])
    require(study.fields(lines[-1]) == frozen["active"], "different activation")
    result = inventory.measure(directory, frozen, directory / "builds", inputs, jobs)
    if current:
        require(current_sources() == inputs, "changed targets")
        result["repeat"] = frozen
    return dict(result, files=files, base=BASE)


def coverage(data, report):
    require(data["base"] == BASE, "wrong base")
    if "repeat" in data:
        import chain_trials

        chain_trials.expect(data["repeat"], chain_trials.HELPERS)
        require(data["files"] == read()["files"], "different original modules")
        report = dict(report, freeze=data["repeat"])
        with measured_sources.library("helpers") as root:
            total, parsed, changed, different = audit.check_inventory(
                data, report, lambda: current_sources(root)
            )
    else:
        with measured_sources.library() as root:
            total, parsed, changed, different = audit.check_inventory(
                data, report, lambda: subjects(data["files"], root)
            )
    earlier = audit.record("final/inventory", None)["cases"]
    known = {
        row["builds"]["plain"]["program"]
        for k in audit.BATCHES
        for row in audit.record(k, None)["cases"].values()
        if "program" in row["builds"]["plain"]
    }
    known.update(b["cold"]["program"] for b in earlier.values() if "program" in b["cold"])
    targets = data["cases"]
    checked = {k: v["learned"] for k, v in targets.items() if all("error" not in b for b in v.values())}
    require(len(checked) == parsed, "inconsistent extraction count")
    graphs = {b["program"] for b in checked.values()}
    modules = {k.split(":")[0] for k in targets}
    groups = {"different": [], "same": [], "rejected": [], "declined": [], "none": [], "error": []}
    for name in sorted(targets):
        if name not in checked:
            key = "error"
        elif name in different:
            key = "different"
        elif name in changed:
            key = "same"
        elif checked[name]["refused"]:
            key = "rejected"
        elif checked[name]["attempts"]:
            key = "declined"
        else:
            key = "none"
        groups[key].append(name)
    result = {
        "files": len(data["files"]),
        "selected": total,
        "modules": len(modules),
        "previous": len(earlier.keys() & targets.keys()),
        "parsed": parsed,
        "graphs": len(graphs),
        "new": len(graphs - known),
        "groups": groups,
    }
    if "repeat" in data:
        prior = read()
        identical = {s for s, v in data["sources"].items() if prior["sources"][s] == v}
        result["unchanged"] = {
            "selected": len(identical),
            "parsed": len(identical & checked.keys()),
            "changed": len(identical.intersection(changed)),
            "different": len(identical.intersection(different)),
        }
    return result


def summary(data, report):
    result = coverage(data, report)
    if "repeat" in data:
        print("Same 151 target names. Subset in unchanged files", result["unchanged"])
    else:
        print(
            "{files} unchanged modules. {selected} selected definitions across {modules} modules.".format(
                **result
            )
        )
    print("{previous} also selected by the concatenation filter.".format(**result))
    print("{parsed} processed in both modes, {graphs} unique graphs, {new} new.".format(**result))
    targets = data["cases"]
    checked = {k: v["learned"] for k, v in targets.items() if all("error" not in b for b in v.values())}
    for label, pred in (
        ("Exposed sites", lambda b: b["sites"] > 0),
        ("Attempted", lambda b: b["attempts"] > 0),
        ("Proof refused", lambda b: b["refused"] > 0),
        ("Rewritten", lambda b: b["graph"] != b["program"]),
    ):
        rows = [b["program"] for b in checked.values() if pred(b)]
        print(f"{label} on {len(rows)} definitions, {len(set(rows))} distinct graphs.")
    for key, names in result["groups"].items():
        print(key, len(names), *(names if len(names) < 12 else []))
    for mode in ("cold", "learned"):
        errors = Counter(v[mode]["error"].strip() for v in targets.values() if "error" in v[mode])
        duration = sum(v[mode]["elapsed_ns"] for v in targets.values()) / 1e9
        print(f"{mode} took {duration:.1f} s in total, {errors.total()} errors", *errors.most_common(5))


def read(path=ARCHIVE):
    with gzip.open(path, "rt") as stream:
        return json.load(stream)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    source = parser.add_mutually_exclusive_group()
    source.add_argument("--collect", type=Path, help="run in a new scratch directory")
    source.add_argument("--archive", type=Path, default=ARCHIVE, help="inspect these measurements")
    source.add_argument(
        "--list", action="store_true", help="print all selected definitions without compiling"
    )
    parser.add_argument("--compiler", type=Path, help="packed compiler with optimizer")
    parser.add_argument("--current", action="store_true", help="repeat the exact list on the final compiler")
    parser.add_argument("--jobs", type=int, default=1)
    args = parser.parse_args()
    if bool(args.collect) != bool(args.compiler):
        parser.error("supply both --collect and --compiler to measure")
    if args.list:
        with measured_sources.library() as root:
            print(*subjects(unchanged(root), root), sep="\n")
        return
    report = audit.audit(audit.record("shared/sharing", None))
    if args.collect:
        data = collect(args.collect.resolve(), args.compiler, report, args.jobs, args.current)
        study.save(args.collect / "raw.json", data)
        summary(data, report)
        target = CURRENT if args.current else ARCHIVE
        (args.collect / target.name).write_bytes(replication.compress(data))
    else:
        summary(read(CURRENT if args.current and args.archive == ARCHIVE else args.archive), report)


if __name__ == "__main__":
    main()
