"""Common CLI and package layout for the three Blood stress workloads."""
import argparse
import json
import os
from pathlib import Path
from random import Random


def emit(shared, block):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", "--scale", type=int, required=True)
    parser.add_argument("--modules", type=int, default=4)
    parser.add_argument("--out-dir", "--out", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=os.getenv("DISP_STRESS_SEED", "0"))
    args = parser.parse_args()
    n, m = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    rng = Random(args.seed)
    modules = [[f"namespace mod_{j}\n"] for j in range(m)]
    modules[0].append(shared(args.edit == "shared"))
    main = ["""namespace bench

@overflow(wrap)
pub fn main() needs { std.sys.Env, std.sys.Stdio } fails { std.sys.IoError, std.Malformed, std.Overflow } {
    let seed = std.num.parse_u64(std.sys.Env.arg(0) ?? "1")?
    let acc = seed"""]
    previous = None
    for j, lines in enumerate(modules):
        for i in range(j * n // m, (j + 1) * n // m):
            edit = args.edit if i == n - 1 else "none"
            # Split a constant differently per block without changing the oracle checksum.
            mask = rng.getrandbits(64)
            body, call = block(i, j, previous, edit, mask)
            lines.append(body)
            main.append(call)
            previous = j
    main.append("""    let out = std.bytes.Bytes.new()
    out.push_hex(acc, 16, .Lower)
    out.push_byte(10)
    std.sys.Stdio.write_out(out)?
}
""")
    files = {root / "main.blood": "\n".join(main)}
    for j, lines in enumerate(modules):
        files[root / f"mod_{j}.blood"] = "\n".join(lines)
    for path in root.glob("mod_*.blood"):
        if path.stem[4:].isdigit() and path not in files:
            path.unlink()
    for path, text in files.items():
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    print(json.dumps({
        "entry": str(root / "main.blood"), "sources": list(map(str, files)),
        "funcs": n, "modules": m,
        "loc": sum(bool(line.strip()) for text in files.values() for line in text.splitlines()),
    }))


def constant(value, mask):
    return f"(0x{value ^ mask:016x}u64 ^ 0x{mask:016x}u64)"
