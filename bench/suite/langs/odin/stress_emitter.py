import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_lit(val: int, mask: int, hex_format: bool = False) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:x}" if hex_format else str(v)
    return f"(u64(0x{v ^ mask:016x}) ~ u64(0x{mask:016x}))"


def emit(kind="funcs"):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, default=4)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()
    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, m = max(1, args.funcs), max(1, args.modules)
    out = args.out_dir.resolve()
    out.mkdir(parents=True, exist_ok=True)
    files = generate(kind, n, m, args.edit, seed)
    for name, text in files.items():
        path = out / name
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    print(json.dumps({
        "entry": str(out / "main.odin"),
        "sources": [str(out / name) for name in files],
        "funcs": n, "modules": m,
        "loc": sum(1 for text in files.values() for line in text.splitlines() if line.strip()),
    }))


def generate(kind, n, m, edit, seed=0):
    c = 0xbf58476d1ce4e5b9 if edit == "shared" else 0x9e3779b97f4a7c15
    if kind == "generics":
        c = 0x2545f4914f6cdd1d if edit == "shared" else 0x94d049bb133111eb
    helpers = {
        "funcs": f"""shared_mix :: proc(x, k: u64) -> u64 {{
    a := (x ~ (x >> 13)) + k + 0x{c:x}
    b := (a ~ (a << 7)) + k*3 + 1
    return b ~ (b >> 17)
}}""",
        "generics": f"""step :: proc(tag: $T, x: u64) -> u64 {{
    s := tag.salt
    a := (x ~ (x >> 13)) + s + 0x{c:x}
    b := (a ~ (a << 7)) * (s | 1)
    return b ~ (b >> 17)
}}""",
        "types": f"""Base :: struct {{ a, b: u64 }}
combine :: proc(x: Base, k: u64) -> Base {{
    a := (x.a ~ (x.b >> 11)) + k + 0x{c:x}
    b := (x.b ~ (a << 5)) + k*3 + 1
    return Base{{a ~ (a >> 17), b ~ (b >> 19)}}
}}""",
    }
    files = {}
    main = ['''package main
import "core:fmt"
import "core:os"
import "core:strconv"

main :: proc() {
    seed := u64(1)
    if len(os.args) > 1 { seed, _ = strconv.parse_u64(os.args[1], 10) }''',
            "    acc := u64(0)" if kind == "types" else "    acc := seed"]
    for mod in range(m):
        lines = ["package main"]
        if mod == 0:
            lines.append(helpers[kind])
        for i in range(mod*n//m, (mod+1)*n//m):
            bad = edit == "bad" and i == n-1
            extra = int(edit == "leaf" and i == n-1)
            mask = seed_mask(seed, i)
            k = 17*i + 3 + extra
            if kind == "types":
                arg = f"prev: Rec_{i-1}" if i else "seed: u64"
                base = "prev.inner" if i else "Base{seed, seed ~ 0x5555555555555555}"
                result = f"combine({base}, {u64_lit(k, mask)})"
                if not bad:
                    result = f"Rec_{i}{{{result}}}"
                lines.append(f"""Rec_{i} :: struct {{ inner: Base }}
lift_{i} :: proc({arg}) -> Rec_{i} {{
    return {result}
}}""")
                prev = f"r_{i-1}" if i else "seed"
                main.append(f"    r_{i} := lift_{i}({prev})")
                main.append(f"    acc = ((acc << 3) | (acc >> 61)) ~ r_{i}.inner.a ~ ((r_{i}.inner.b << 1) + {i})")
                continue
            if kind == "generics":
                salt = (i*0x9e3779b97f4a7c15 + 0xbf58476d1ce4e5b9 + extra) % 2**64
                field = "wrong" if bad else "salt"
                lines.append(f"Tag_{i} :: struct {{ {field}: u64 }}")
                lines.append(f"tag_{i} :: Tag_{i}{{{u64_lit(salt, mask, hex_format=True)}}}")
                call = f"step(tag_{i}, acc)"
            else:
                lines.append(f"""fn_{i} :: proc(x: u64) -> u64 {{
    v := shared_mix(x, {'false' if bad else u64_lit(k, mask)})
    a := (v ~ (v >> 11)) + {31*i+7}
    b := (a & 1) == 0 ? (a + {13*i+5}) ~ (a << 5) : (a ~ {29*i+11}) + (a >> 3)
    return b ~ (b >> 19)
}}""")
                call = f"fn_{i}(acc)"
            main.append(f"    acc = {call} ~ ((acc << 1) + {i})")
        files[f"mod_{mod}.odin"] = "\n\n".join(lines) + "\n"
    main.extend(['    fmt.printf("%016x\\n", acc)', "}"])
    files["main.odin"] = "\n".join(main) + "\n"
    return files


if __name__ == "__main__":
    emit()
