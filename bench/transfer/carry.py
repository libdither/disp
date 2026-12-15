"""Reuse the earlier compiler's chosen native functions on a changed optimizer.

Only the choice of function names transfers. Require certified binding, fresh
checked lowering, the same application code and an unchanged optimizer DAG.
The tool is an experimental --recursive --derive executable.
"""

import argparse
import hashlib
import json
import shutil
from pathlib import Path

import activation
import chain_trials
import codecs_study as io
import engines
import forward_trials as forward
import frozen
from study import ROOT, digest, read, require, save

BUILDER = "d0fa5a76678ccc4c38e7dacd60719157b15bc3bfdfe5d6f7745314e3f48c211e"


def compile_image(src, compiler, path):
    log, time = io.invoke([compiler, "self-build", "--with-optimizer", "-o", path], src, limit=8000)
    path.chmod(0o755)
    require(log[-1].startswith("disp self-build: BUILT "), "missing build report")
    print(path.name, digest(path), round(time / 1e9, 3), *log[:-1], flush=True)
    return {"log": log[:-1], "digest": digest(path), "elapsed_ns": time}


def attest(plain, successor, selection):
    require(digest(plain) == io.OPT, "wrong baseline")
    names = activation.check(selection)[-1]["active"]
    control, boot, data, slots, dag = engines.layout(plain.read_bytes(), 17)
    code, other, table, descriptors, graph = engines.layout(successor.read_bytes(), 17 + len(names))
    require(boot == other and graph == dag, "different entry point or graph")
    require(slots == descriptors[:17] and table.startswith(data), "different constants or initial views")
    require(
        code.startswith(control) and len(code) - len(control) == selection["layout"]["added"],
        "different code",
    )
    extra = descriptors[17:]
    require(extra[0][1] == 0x400000 + 125 + len(control), "wrong code placement")
    require([row[3] for row in extra] == [row[3] for row in selection["layout"]["slots"]], "different arity")
    return {
        "program": hashlib.sha256(dag).hexdigest(),
        "extra_bytes": len(code) - len(control),
        "body": hashlib.sha256(code[len(control) :]).hexdigest(),
        "slots": [list(r) for r in extra],
    }


def build(root, base, checker, selection):
    # The packer is separate. No edit to the measured compiler source or to
    # the optimizer under test. Check the two new bodies at installation.
    require(digest(checker) == BUILDER and digest(base / "compiler") == io.BUILDER, "unexpected packer")
    trials = activation.check(selection)
    names = trials[-1]["active"]
    require(names and all(n in activation.CHOICES for n in names), "missing active changes")
    require(not root.exists(), "choose a new build directory")
    folder = root / "installer"
    shutil.copytree(base / "builder", folder)
    path = folder / "lib/frontend/cli.disp"
    text = path.read_text()
    hook = "if (native) { cli_view_names(pack) }"
    gate = "CompilerWork.prover(nm) && certify_extraction("
    emitted = "let (bytes, tcs) := x86_emit_fo_mod(fo)"
    require(all(text.count(q) == 1 for q in (hook, gate, emitted)), "different compiler template")
    additions = json.dumps(names)
    text = text.replace(hook, "if (native) { cli_view_names(pack) ++ " + additions + " }")
    text = text.replace(
        gate, "(CompilerWork.prover(nm) || not(raw_mem(cli_view_names(true), nm))) && certify_extraction("
    )
    path.write_text(text.replace(emitted, emitted + activation.VERIFY))
    packer = compile_image(folder, checker, root / "packer")
    program = compile_image(base / "source", root / "packer", root / "optimizer")
    require(
        program["log"]
        == ["checked Program.encode_tree", "checked Program.decode_tree", *("verified " + n for n in names)],
        "unverified native entries",
    )
    layout = attest(base / "optimizer", root / "optimizer", selection)
    record = {
        "names": names,
        "parent": trials[-1]["compiler"],
        "packer": packer,
        "program": program,
        "layout": layout,
    }
    save(root / "installed.json", record)
    return record


def inventory(dest, base, compiler):
    """Change only the selector. Try the saved equations in ledger order."""
    import ranking

    shutil.copytree(base / "source", dest / "source")
    path = dest / "source/lib/flywheel/derive/search.disp"
    source = path.read_text()
    require(source.count(ranking.OLD) == 1, "different selector")
    path.write_text(source.replace(ranking.OLD, ranking.NEW))
    record = compile_image(dest / "source", compiler, dest / "optimizer")
    save(dest / "installed.json", record)
    return record


# The code runs again against a different DAG. Check the non-address
# fields of the descriptors against the earlier verified executable.
PRIOR_BODY = "c8e722eecbf78ddfdf5e30d0fb9e0f92939d8a3481f25c9e28415f1bb4a5e5e1"
PACKER = "dd14380a42113c220529d7053b8921524b50b6dc675829e008be0fa901918fa5"


def compilers():
    """The two optimizer images and their fixed-order controls, rebuilt from the same source."""
    return {
        "reference": io.OPT,
        "reference-bank": "c99d0b0fac8144cd66a18be0fe4ec2c76edf0569c07407329b396f6ea695d4c6",
        "carried": "ddae7213f323db7c66b3259e81ec01e652184a9a598b9e4510226f8b18df664f",
        "carried-bank": "253185c2f1aa69010af79aae92257a7b07f1bf849a838573cb140e353181cc28",
    }


def verify_provenance(record, selection):
    trial = activation.check(selection)[-1]
    names = trial["active"]
    require(names and record["names"] == names and record["parent"] == trial["compiler"], "wrong lineage")
    packer, program = record["packer"], record["program"]
    require(packer["digest"] == PACKER and packer["log"] == [], "different checking packer")
    require(program["digest"] == compilers()["carried"], "different checked optimizer")
    require(
        program["log"]
        == ["checked Program.encode_tree", "checked Program.decode_tree", *("verified " + n for n in names)],
        "incomplete lowerings",
    )
    layout = record["layout"]
    previous = selection["layout"]
    require(layout["body"] == PRIOR_BODY and layout["extra_bytes"] == previous["added"], "wrong bodies")
    require(len(layout["slots"]) == len(names), "wrong entry count")
    old = previous["slots"]
    new = layout["slots"]
    for lhs, rhs in zip(old, new, strict=True):
        require(
            lhs[3] == rhs[3] and all(lhs[i] - old[0][i] == rhs[i] - new[0][i] for i in (1, 2)), "wrong table"
        )
    require(min(packer["elapsed_ns"], program["elapsed_ns"]) > 0, "missing build times")
    return packer["elapsed_ns"] + program["elapsed_ns"]


def hydrate(store, training, fit):
    """Use only the validated, data-only history. Inputs never contain executable code."""
    history, files = forward.dual.histories(training, forward.REVISION, "f")["learned"]
    chosen = io.validate_fit(fit)
    require(chosen != "none", "no validated I/O selection")
    store.mkdir()
    for key, contents in files.items():
        (store / key).write_bytes(contents)
    io.select(store, chosen)
    return {"equations": history["active"]["equations"], "io-active": io.key(chosen)}


def bundle(root, base, lean, training, selection, fit):
    from time import monotonic_ns

    require(frozen.key(ROOT) == forward.REVISION[0] and digest(lean) == io.LEAN, "wrong build source")
    io.check_setup(read(base / "setup.json"))
    started = monotonic_ns()
    checker = activation.checking_builder(root / "checking", lean)
    preparation = monotonic_ns() - started
    record = build(root / "candidate", base, checker, selection)
    verify_provenance(record, selection)
    pointers = hydrate(root / "candidate/store", training, fit)
    save(root / "bundle.json", {"pointers": pointers, "checker_ns": preparation, "checker": digest(checker)})
    return root / "candidate"


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--codecs", type=Path, required=True, help="the output directory of codecs_study.py --run")
    p.add_argument("--lean", type=Path, required=True)
    p.add_argument("--out", type=Path, required=True)
    p.add_argument("--selection", type=Path, default=activation.ARCHIVE)
    p.add_argument("--equations", type=Path, default=forward.ARCHIVE)
    args = p.parse_args()
    base = args.codecs.resolve()
    root = args.out.resolve()
    selection = chain_trials.archive(args.selection)["selection"]
    training = chain_trials.archive(args.equations)["training"]
    package = bundle(root, base, args.lean.resolve(), training, selection, read(base / "fit/trained.json"))
    print("Optimizer", package / "optimizer")
    print("State", package / "store")


if __name__ == "__main__":
    main()
