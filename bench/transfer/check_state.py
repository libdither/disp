"""Destructive cases operate on copies of an experimental store, never the frozen one."""

import argparse
import hashlib
import os
import shutil
import subprocess
from pathlib import Path
from tempfile import TemporaryDirectory
from time import perf_counter

from study import HERE, ROOT, fields, invoke, require, verify
from trees import encode, nats, sequence


def check(directory):
    frozen = verify(directory)
    with TemporaryDirectory() as tmp:
        folder = Path(tmp)
        state = folder / "state"
        shutil.copytree(directory / "store", state)
        target = folder / "output"
        pointer = state / "equations"
        old = pointer.read_text()
        require(old == frozen["active"]["equations"], "different active history")
        compiler = directory / "disp"
        command = [compiler, "opt", "--recursive", "--derive", f"--state-dir={state}"]

        def reject(label, args, reason):
            start = perf_counter()
            result = subprocess.run(
                command + args,
                cwd=ROOT,
                env=dict(os.environ, DISP_ROOT=str(ROOT)),
                timeout=180,
                text=True,
                capture_output=True,
                check=False,
            )
            require(result.returncode and reason in result.stderr, f"{label} failed {result!r}")
            require(not target.exists(), "unexpected installation")
            print(f"{label} passed in {perf_counter() - start:.2f} s", flush=True)

        alias = folder / "alias.disp"
        original = (HERE / "train/quote.disp").read_text()
        alias.write_text(
            original.replace("../../../lib/", f"{ROOT}/lib/")
            .replace("quote", "alias")
            .replace("join", "different_name")
        )
        reject(
            "renamed training program",
            [f"--target={alias}:alias", f"--out={target}"],
            "reused extracted program",
        )
        spec = f"{HERE}/validate/frame.disp:framed"
        reject("validation leakage", [f"--target={spec}", f"--out={target}"], "reused extracted program")
        reject("mixed training and replay", [f"--target={spec}", f"--train-target={spec}"], "incompatible")
        reject("unbounded search", [f"--target={spec}", "--fuel=513"], "invalid number")
        bad = folder / "bad.disp"
        bad.write_text(f'open use "{ROOT}/lib/surface.disp"\nwrong : Nat := false\n')
        reject(
            "ill-typed source", [f"--target={bad}:wrong", f"--out={target}"], "kernel verification failed"
        )
        demo = f"{HERE}/dev/chunks.disp:chunks"
        reject("expired search", [f"--target={demo}", "--time-ms=0", f"--out={target}"], "expired")
        require(pointer.read_text() == old, "failed search moved the active pointer")
        # A perfectly hash-consistent ledger can still suggest a false law.
        # Exchange the first two operands in both training and validation.
        start = perf_counter()
        forged = (state / old).read_bytes().replace(b" oacoaobc ", b" oacoobac ")
        fake = hashlib.sha256(b"derived-equations-v1:" + forged).hexdigest()
        require(fake != old, "missing direct equation in this history")
        (state / fake).write_bytes(forged)
        pointer.write_text(fake)
        binary = folder / "fallback"
        out, _, _ = invoke(command + [f"--target={demo}", "--fuel=1", f"--out={binary}"], 180)
        build = fields(out.decode().strip().splitlines()[-1])
        require(build["state"] == fake and build["attempts"] == "1", "forged equation was not attempted")
        require(build["graph"] == build["program"] and build["valid"] == "0", "false rule installed")
        payload = encode(sequence([nats([1]), nats([]), nats([2, 0])]))
        result, _, _ = invoke([binary], 45, payload)
        require(result == encode(nats([1, 2, 0])), "incorrect fallback")
        for invalid in (b"", b"\\x02", b"\\x00\\x00", b"\\x03"):
            run = subprocess.run([binary], input=invalid, capture_output=True, timeout=45, check=False)
            require(run.returncode == 2 and not run.stdout, "accepted invalid tree stream")
        print(
            f"false hint, fallback and input rejection passed in {perf_counter() - start:.2f} s", flush=True
        )
        pointer.write_text(old)
        with (state / old).open("ab") as file:
            file.write(b"corrupt")
        reject("corrupt equation object", ["--info"], "corrupt object")
        pointer.write_text("../escape")
        reject("invalid object ID", ["--info"], "invalid object id")
    verify(directory)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    check(parser.parse_args().directory.resolve())
