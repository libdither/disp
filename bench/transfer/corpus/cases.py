"""Exploratory transfer to programs processing two complete Disp source files.

The author chose these structures after inspecting the previous profiles.
Use the already frozen compiler, histories and six configurations. Include
every case, score the second file, report the first separately. Require
two native wins over the ordinary compiler and one fresh attempt in each
of two consumer profiles at least two bits from training and validation
and absent from every earlier profiled test. Require two native wins over
four attempts, both controls unchanged, no failed measurements, and no
material native loss against the ordinary compiler. Score process results
separately. Encoding the input for the tree ABI is outside both clocks.
"""

from hashlib import sha256
from pathlib import Path

from trees import Case, nat, sequence

FILES = (
    (
        "lib/char.disp",
        "0ea2bcabf55aaacabe1252d367613d5c32bb22e938e695e5d7902fc995a0087d",
    ),
    (
        "core/primitives.disp",
        "7cc12b6724a3ab88e85839b92d7fff9f87188b58947f7fbb7a2eab5c5ec30080",
    ),
)


def byte(n):
    if not n:
        return None
    high = byte(n >> 1)
    return (None, high) if n & 1 else (high,)


def text(data):
    return sequence(map(byte, data))


def blocks(data, width):
    return [data[i : i + width] for i in range(0, len(data), width)]


def rope(parts):
    if not parts:
        return None
    if len(parts) == 1:
        return (text(parts[0]),)
    middle = len(parts) // 2
    return rope(parts[:middle]), rope(parts[middle:])


def breaks(data):
    lf = byte(10)
    return (rope(blocks(data, 16)), lf), (lf, nat(data.count(b"\n")))


def backward(data):
    lines = data.split(b"\n")
    if lines.pop():
        raise ValueError("expected complete lines")
    return (sequence(map(text, lines)), byte(10)), text(data.replace(b"\t", b"")[::-1])


def buffer(data):
    pages = reversed(blocks(data, 64))
    extra = b"end"
    return (sequence(map(text, pages)), text(extra)), text(data + b"\x00\x00" + extra)


def record(data):
    rows = data.splitlines(keepends=True)
    if b"".join(rows) != data:
        raise ValueError("lost line endings")
    parts = sequence((text(row[:-1]), byte(row[-1])) for row in rows)
    metadata = nat(len(rows))
    result = (metadata,)
    for b in reversed(data):
        result = (byte(b), result)
    return (parts, metadata), result


def seek(data):
    return (sequence(map(text, blocks(data, 32))),), nat(len(data.partition(b"\t")[0]))


def trim(data):
    return (sequence(map(text, blocks(data, 32))), byte(10)), text(
        data.removesuffix(b"\n")
    )


def cases():
    sources = []
    for name, expected in FILES:
        raw = (Path(__file__).resolve().parents[3] / name).read_bytes()
        if sha256(raw).hexdigest() != expected:
            raise ValueError(f"source bytes changed in {name}")
        sources.append(raw)

    def program(name, group, description, f):
        small = [b"", b"\n", b"\tA\n\n", b"\x00\xff\t\n", b"a" * 32 + b"\t\n"]
        if f is not backward:
            small.append(b"missing LF")
        return Case(
            name,
            group,
            description,
            list(map(f, small)),
            [(len(raw), *f(raw)) for raw in sources],
        )

    return [
        program("line_breaks", "scan", "Count line breaks in a balanced rope", breaks),
        program(
            "backward_text",
            "scan",
            "Read lines backwards while removing tabs",
            backward,
        ),
        program(
            "padded_buffer",
            "seal",
            "Restore page order and append a double NUL",
            buffer,
        ),
        program(
            "source_record",
            "seal",
            "Serialize line records with metadata at EOF",
            record,
        ),
        program("first_tab", "boundary", "Find the byte offset of the first tab", seek),
        program("strip_eol", "boundary", "Drop just the final LF if present", trim),
    ]
