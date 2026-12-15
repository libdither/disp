"""Independent small oracles for changed specifications and nonstandard inputs."""

import argparse
import collections
import itertools
import math
import random
import re
import subprocess
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

from run import (
    GAMES,
    ROOT,
    compare,
    compile_all,
    compile_program,
    prepare_inputs,
)

# New equations, rules, data and reductions. No benchmark name is passed to a generator.
OTHER = {
    "matrix": """
a : Matrix := matrix({i, j} => reciprocal([
    triangular(j), linear(index_sum(i, i)), linear(j), constant(3)
]))
main := print_norm(largest_singular_value(a, 2))
""",
    "orbit": """
view : SquareView := square_view("-2", "-1.25", "3")
steps : Orbit := bounded_orbit(13, "1.75", {z} => add_pixel(square(conjugate(z))))
main := portable_bitmap(view, steps)
""",
    "mechanics": """
a : Body := body("1.5", ["-1", "0", "0"], ["0", "0.2", "0.1"])
b : Body := body("2", ["1", "0", "0"], ["0", "-0.2", "0"])
pair_system : Gravity := newtonian("1", "1", [a, b])
main := energy_before_after(symplectic_euler(initial_velocities(pair_system), "0.02"))
""",
    "permutations": """
walk : PrefixWalk := steps_until_one({k} => rotate_prefix(k))
main := print_statistics("Rotations", over_rotations(walk, (total_sum, maximum(4))))
""",
    "spigot": """
one := {k} => affine(0, k, 1)
terms : LinearFraction := at_term({k} => transform(one(k), one(k), affine(0, k, 4)))
main := grouped_digits(spigot(terms, 0, 1, 10), 7)
""",
    "trees": """
fold : TreeFold := sum_tree(3, 2)
series : DepthSeries := depths(1, 3, powers_of_two(2))
main := perfect_trees(fold, series, stretch_by(2), 1)
""",
    "records": """
rng : Congruential := lcg(11, "5", "3", "97")
main := wrapped_records(7, rng, [
    record("fixed", 2, cycle_text("AxZ")),
    record("random", 1, weighted("ABCD", ["1", "2", "4", "1"])),
    record("later", 3, weighted("XY", ["2", "1"]))
])
""",
    "translate": """
rename : Translation := letters("ABC", "XYZ")
main := map_records(37, same_order(rename))
""",
    "regex": """
edits := [substitute("ab|bb", "<>"), replace_between('<', '>', 0, "|"),
    replace_between('|', '|', 1, "x"), substitute("x", "YY")]
main := match_report(without_headers(41), patterns(["aa|bb", "[ax]b", "aaa"]), edits)
""",
    "windows": """
source : LetterStream := record_letters("X", "ACGT")
main := window_report(source, [3, 1], ["TT", "AAA", "GAAA", "ACGT", "AACGTGACT", "ACGTACGTACGTACGTACGTACGTACGTA"])
""",
}


def variant(compiler, folder, family):
    source = folder / f"{family}.disp"
    source.write_text(
        f'open use "{ROOT}/lib/surface_core.disp"\n'
        f'open use "{ROOT}/lib/stage/{family}.disp"\n' + OTHER[family]
    )
    compile_program(compiler, source, folder / family)


def call(exe, *args, data=b"", status=0):
    p = subprocess.run(
        [exe, *map(str, args)],
        capture_output=True,
        check=False,
        input=data,
        env={},
        cwd=exe.parent,
        timeout=15,
    )
    if p.returncode != status or p.stderr:
        raise AssertionError(f"{exe.name} {args} exit {p.returncode}: {p.stderr[:100]!r}")
    return p.stdout


def expect(actual, expected):
    if isinstance(expected, str):
        expected = expected.encode()
    if actual != expected:
        i = next(
            (i for i, (x, y) in enumerate(zip(actual, expected)) if x != y), min(len(actual), len(expected))
        )
        raise AssertionError(f"byte {i}: want {expected[i : i + 80]!r}, got {actual[i : i + 80]!r}")


def norm(n, entry, pairs):
    def multiply(v, f):
        return [sum(v[j] * f(i, j) for j in range(n)) for i in range(n)]

    def gram(v):
        return multiply(multiply(v, entry), lambda i, j: entry(j, i))

    u = [1.0] * n
    for _ in range(pairs):
        v = gram(u)
        u = gram(v)
    return f"{math.sqrt(sum(x * y for x, y in zip(u, v)) / sum(y * y for y in v)):.9f}\n"


def bitmap(n, left, bottom, extent, radius, count, conjugate):
    out = bytearray(f"P4\n{n} {n}\n".encode())
    for y in range(n):
        row = bytearray((n + 7) // 8)
        for x in range(n):
            a = left + x * (extent / n)
            b = bottom + y * (extent / n)
            r = i = 0.0
            for _ in range(count):
                if conjugate:
                    i = -i
                r, i = r * r - i * i + a, 2 * r * i + b
                if r * r + i * i > radius * radius:
                    break
            else:
                row[x // 8] |= 128 >> (x % 8)
        out.extend(row)
    return bytes(out)


def energy(n):
    p, q = [-1.0, 0.0, 0.0], [1.0, 0.0, 0.0]
    v, w = [0.0, 0.2, 0.1], [0.0, -0.2, 0.0]

    def value():
        return 0.75 * sum(x * x for x in v) + sum(x * x for x in w) - 3 / math.dist(p, q)

    before = value()
    for _ in range(n):
        magnitude = 0.02 / math.dist(p, q) ** 3
        for k in range(3):
            d = (p[k] - q[k]) * magnitude
            v[k] -= d * 2
            w[k] += d * 1.5
            p[k] += v[k] * 0.02
            q[k] += w[k] * 0.02
    return f"{before:.9f}\n{value():.9f}\n"


def rotations(n):
    total, maximum = 0, 4
    for p in itertools.permutations(range(1, n + 1)):
        steps = 0
        while (k := p[0]) > 1:
            p = p[1:k] + p[:1] + p[k:]
            steps += 1
        total += steps
        maximum = max(steps, maximum)
    return f"{total}\nRotations({n}) = {maximum}\n"


def grouped(text, width):
    return "".join(
        f"{text[i : i + width]:<{width}}\t:{min(i + width, len(text))}\n" for i in range(0, len(text), width)
    )


def trees(n):
    depth = max(n, 4)

    def check(d):
        return 3 * 2**d + 2 * (2**d - 1)

    lines = [f"stretch tree of depth {depth + 2}\t check: {check(depth + 2)}"]
    for d in range(1, depth + 1, 3):
        count = 2 ** (depth - d + 2)
        lines.append(f"{count}\t trees of depth {d}\t check: {count * check(d)}")
    lines.append(f"long lived tree of depth {depth - 1}\t check: {check(depth - 1)}")
    return "\n".join(lines) + "\n"


def wrapped(data, width):
    return b"".join(data[i : i + width] + b"\n" for i in range(0, len(data), width))


def records(n):
    seed = 11

    def draw(cuts, chars):
        nonlocal seed
        seed = (5 * seed + 3) % 97
        return next(c for x, c in zip(cuts, chars) if x * 97 > seed * cuts[-1])

    fixed = (b"AxZ" * n)[: 2 * n]
    first = bytes(draw([1, 3, 7, 8], b"ABCD") for _ in range(n))
    last = bytes(draw([2, 3], b"XY") for _ in range(3 * n))
    return b">fixed\n" + wrapped(fixed, 7) + b">random\n" + wrapped(first, 7) + b">later\n" + wrapped(last, 7)


def matches(raw, patterns, edits):
    text = re.sub(rb">.*\n|\n", b"", raw).decode()
    lines = [f"{pat} {len(re.findall(pat, text))}" for pat in patterns]
    initial = len(text)
    for pat, replacement in edits:
        text = re.sub(pat, replacement, text)
    return "\n".join(lines) + f"\n\n{len(raw)}\n{initial}\n{len(text)}\n"


def windows(text, widths, queries):
    text = text.decode().upper()
    out = ""
    for k in widths:
        counts = collections.Counter(text[i : i + k] for i in range(len(text) - k + 1))
        for word, count in sorted(counts.items(), key=lambda t: (-t[1], t[0])):
            out += f"{word} {100 * count / (len(text) - k + 1):.3f}\n"
        out += "\n"
    for query in queries:
        count = sum(text.startswith(query, i) for i in range(len(text)))
        out += f"{count}\t{query}\n"
    return out


def changed(folder):
    for n in (1, 2, 7, 33, 67):
        expect(call(folder / "matrix", n), norm(n, lambda i, j: 1 / (j * (j + 1) / 2 + 2 * i + j + 3), 2))
        expect(call(folder / "orbit", n), bitmap(n, -2, -1.25, 3, 1.75, 13, True))
        expect(call(folder / "mechanics", n), energy(n))
        expect(call(folder / "spigot", n), grouped("0" + "3" * (n - 1), 7))
        expect(call(folder / "records", n), records(n))
    for n in (1, 2, 3, 5, 7):
        expect(call(folder / "permutations", n), rotations(n))
        expect(call(folder / "trees", n), trees(n))
    expect(call(folder / "spigot", 4097), grouped("0" + "3" * 4096, 7))
    expect(call(folder / "records", 2219), records(2219))
    rng = random.Random(501)
    for n in (0, 1, 2, 21, 31, 32, 33, 63, 98, 250, 100013):
        text = bytes(rng.choices(b"AcGt", k=n)) + b"ACGT" * 10
        inp = b">XENIA\nAAAA\n>X data\n" + wrapped(text, 29) + b">Y\nGGGGGG"
        expected = windows(text, [3, 1], ["TT", "AAA", "GAAA", "ACGT", "AACGTGACT", "ACGT" * 7 + "A"])
        expect(call(folder / "windows", data=inp), expected)
        body = bytes(rng.choices(b"aAbcDEFz", k=n))
        expect(
            call(folder / "translate", data=b">a\n" + wrapped(body, 41)),
            b">a\n" + wrapped(body.upper().translate(bytes.maketrans(b"ABC", b"XYZ")), 37),
        )
        raw = b">a\n|||abbb<x>aaaaa\n" + wrapped(bytes(rng.choices(b"ax|<>b", k=n)), 41) + b">tail"
        expect(
            call(folder / "regex", data=raw),
            matches(
                raw,
                ["aa|bb", "[ax]b", "aaa"],
                [("ab|bb", "<>"), ("<[^>]*>", "|"), (r"\|[^|]+\|", "x"), ("x", "YY")],
            ),
        )


def standard(folder):
    prepare_inputs(folder, [1000])
    for name, spec in GAMES.items():
        with open(folder / "input1000" if "stdin" in spec else "/dev/null", "rb") as inp:
            compare({"disp": folder}, name, "small", inp, 0, None)
        expect(call(folder / name, "-1", status=2), b"")
        expect(call(folder / name, "1", "2", status=2), b"")
        if "stdin" not in spec:
            for bad in ("", "x", "123x", "999999999999999999999"):
                expect(call(folder / name, bad, status=2), b"")
    for n in (1, 7, 8, 17, 31, 64, 127):
        expect(call(folder / "mandelbrot", n), bitmap(n, -1.5, -1, 2, 2, 50, False))
        expect(
            call(folder / "spectralnorm", n),
            norm(n, lambda i, j: 1 / ((i + j) * (i + j + 1) / 2 + i + 1), 10),
        )
    for n, (checksum, maximum) in enumerate([(0, 0), (-1, 1), (2, 2), (4, 4), (11, 7), (49, 10)], 1):
        expect(call(folder / "fannkuchredux", n), f"{checksum}\nPfannkuchen({n}) = {maximum}\n")
    expect(call(folder / "pidigits", 13), grouped("3141592653589", 10))
    expect(call(folder / "nbody", 0), "-0.169075164\n" * 2)
    expect(call(folder / "knucleotide", data=b">THREE\nACGTNX\n", status=2), b"")
    expect(call(folder / "knucleotide", data=b">THREEfold\nACGT\n", status=2), b"")
    table = bytes.maketrans(b"ACGTUMRWSYKVHDBN", b"TGCAAKYWSRMBDHVN")
    samples = [b"A", b"AcGTN" * 12, b"aCgtUMRwsYKVhdBn" * 70001, b"GGt"]
    raw = b"".join(b">id\n" + wrapped(s, 61).replace(b"\n", b"\r\n") for s in samples)
    expected = b"".join(b">id\n" + wrapped(s.upper()[::-1].translate(table), 60) for s in samples)
    expect(call(folder / "revcomp", data=raw.rstrip()), expected)


def rejects(compiler, folder):
    source = folder / "bad.disp"
    target = folder / "bad"
    source.write_text("main := 0\n")
    for flag in (
        "--raw",
        "--certify",
        "--no-x86-opt",
        "--arg=x",
        "--nat-arg=1",
        "--target=bin",
        "--target=wasm",
        "--emit-dag",
    ):
        compile_program(compiler, source, target, flag, error=b"staged builds require")
    for text, error in [
        ('main := ("stage.x86-64", [256])', b"expected a staged"),
        ('main := ("stage.x86-64", [])', b"expected a staged"),
        ('main := ("stage.x86-64", [[1]])', b"expected a staged"),
        ('main : Nat := "wrong"', b"main"),
        (
            f'open use "{ROOT}/lib/stage/orbit.disp"\nmain := portable_bitmap(square_view("0", "0", "2"), bounded_orbit(0, "2", square))',
            b"invalid orbit",
        ),
    ]:
        source.write_text(f'open use "{ROOT}/lib/surface_core.disp"\n' + text + "\n")
        compile_program(compiler, source, target, error=error)
    for code, error in [
        ('go("missing")', b"unresolved relocation"),
        ('block([mark("a"), mark("a")])', b"duplicate label"),
    ]:
        source.write_text(
            f'raw open use raw "{ROOT}/lib/x86/elf64.disp"\n'
            f'raw open use raw "{ROOT}/lib/stage/code.disp"\n'
            f"main := x86_stage_link({code})\n"
        )
        compile_program(compiler, source, target, error=error)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path)
    parser.add_argument("--jobs", type=int, default=2)
    args = parser.parse_args()
    compiler = args.compiler.resolve()
    with tempfile.TemporaryDirectory(prefix="game-tests-") as tmp:
        folder = Path(tmp)
        with ThreadPoolExecutor(args.jobs) as pool:
            list(pool.map(lambda name: variant(compiler, folder, name), OTHER))
        for name, fn in [
            ("changed", lambda: changed(folder)),
            ("rejections", lambda: rejects(compiler, folder)),
            ("build standard", lambda: compile_all(compiler, folder, GAMES, args.jobs)),
            ("standard", lambda: standard(folder)),
        ]:
            start = time.monotonic()
            fn()
            print(f"{name} {time.monotonic() - start:.3f}s", flush=True)
