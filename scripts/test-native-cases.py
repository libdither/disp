#!/usr/bin/env python
"""Run checked source fixtures through the native loader. Each section is a fresh root."""

import argparse
from pathlib import Path
import re
from shutil import copyfile
import subprocess
from tempfile import TemporaryDirectory
from time import monotonic

ROOT = Path(__file__).resolve().parents[1]


def read_cases(path):
    case = None
    for line, text in enumerate(path.read_text().splitlines(keepends=True), 1):
        if text.startswith("/// "):
            if case:
                yield case
            spec = text[4:].strip()
            if spec != "accept" and not spec.startswith("reject "):
                raise ValueError(f"{path}:{line}: invalid expectation")
            case = [line, None if spec == "accept" else spec[7:], ""]
        elif case:
            case[2] += text
        elif text.strip():
            raise ValueError(f"{path}:{line}: missing expectation")
    if case:
        yield case


def run(compiler, path, work):
    cases = list(read_cases(path))
    if not cases:
        raise ValueError(f"empty fixture {path}")
    pending = {}
    for i, (line, reason, source) in enumerate(cases, 1):
        if not source.strip():
            raise ValueError(f"{path}:{line}: empty program")
        name = f"{i:03}.test.disp"
        (work / name).write_text(source)
        pending[name] = line, reason
    # A failing check must name the expected definition or diagnostic, never
    # just return a nonzero exit. Require the final summary and every result.
    failures = []
    timing = []
    summary = None
    start = monotonic()
    env = {"DISP_ROOT": str(ROOT), "PATH": "/nonexistent"}
    with subprocess.Popen([compiler, "test", "--verify", "--profile", *pending],
                          text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                          cwd=work, env=env) as process:
        for text in process.stdout:
            match = re.fullmatch(r"(PASS|FAIL) (\d+\.test\.disp)(?: |: )(.*)\n", text)
            if not match:
                if text.startswith("disp test:"):
                    summary = text.strip()
                else:
                    print(text, end="")
                continue
            state, name, result = match.groups()
            line, reason = pending.pop(name)
            elapsed = monotonic() - start
            timing.append((elapsed, line))
            start = monotonic()
            if reason is None:
                good = state == "PASS"
            else:
                good = state == "FAIL" and re.search(r"(?<!\w)" + re.escape(reason) + r"(?!\w)", result)
            if not good:
                failures.append(f"{path}:{line}: expected {reason or 'accept'}, got {state} {result}")
                print(failures[-1], flush=True)
        status = process.wait()
    expected = sum(reason is not None for _, reason, _ in cases)
    print(f"{path.name} · {len(timing)}/{len(cases)} cases · {expected} expected rejections")
    for elapsed, line in sorted(timing, reverse=True)[:5]:
        print(f"  {path.name}:{line} {elapsed:.3f}s")
    prefix = f"disp test: {len(cases) - expected} file(s) ok, {expected} failed ("
    if failures or pending or status != int(expected > 0) or not (summary or "").startswith(prefix):
        raise SystemExit(f"{path.name}: {len(failures)} mismatches, {len(pending)} missing, exit {status}, {summary}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("files", nargs="*", type=Path, default=sorted((ROOT / "test").glob("*.cases")))
    args = parser.parse_args()
    if not args.files:
        parser.error("no fixtures")
    for path in args.files:
        with TemporaryDirectory(prefix="disp-cases-") as tmp:
            for module in (ROOT / "test/fixtures").glob("*.disp"):
                copyfile(module, Path(tmp) / module.name)
            run(args.compiler.resolve(), path, Path(tmp))
