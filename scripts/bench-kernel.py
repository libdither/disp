"""Cold native checker measurements. Run under scripts/capped.sh for each build."""

import argparse
import os
from pathlib import Path
import subprocess
from tempfile import TemporaryDirectory
import time


def run(compiler, path):
    start = time.monotonic()
    with subprocess.Popen([compiler, "test", "--verify", "--profile", path]) as child:
        _, status, usage = os.wait4(child.pid, 0)
        child.returncode = os.waitstatus_to_exitcode(status)
        if child.returncode:
            raise SystemExit(child.returncode)
    cpu = usage.ru_utime + usage.ru_stime
    print(f"{path.stem} cpu={cpu:.2f}s wall={time.monotonic()-start:.2f}s "
          f"rss={usage.ru_maxrss/1024:.1f}MiB", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--cases", type=Path, default=Path("core/kernel.test.disp"))
    parser.add_argument("--runs", type=int, default=3)
    args = parser.parse_args()
    os.environ["DISP_ROOT"] = str(Path.cwd())
    # Resolve the common cases against the build under test, even for an older fixture.
    source = args.cases.read_text().replace('"../lib/', '"lib/').replace('"../test/', '"test/')
    for name in ("primitives", "eff", "sym_machine", "store_flat", "kernel"):
        source = source.replace(f'"{name}.disp"', f'"core/{name}.disp"')
    with TemporaryDirectory() as scratch:
        (Path(scratch) / "test").symlink_to(Path.cwd() / "test", target_is_directory=True)
        cases = Path(scratch) / "core.disp"
        cases.write_text(source)
        inputs = [cases]
        for module in ("nat.opt", "x86/verify_laws", "io"):
            path = Path(scratch) / (Path(module).name + ".disp")
            path.write_text(f'open use "lib/{module}.disp"\ntest t = t\n')
            inputs.append(path)
        for _ in range(args.runs):
            for path in inputs:
                run(args.compiler.resolve(), path)


if __name__ == "__main__":
    main()
