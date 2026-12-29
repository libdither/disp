from __future__ import annotations

import sys

COMP_TRANS = bytes.maketrans(
    b"ABCDGHKMNRSTUVWYabcdghkmnrstuvwy",
    b"TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR",
)


def solve(data: bytes) -> bytes:
    out = bytearray()
    header: bytes | None = None
    seq_parts: list[bytes] = []

    def flush() -> None:
        if header is None and not seq_parts:
            return
        if header is not None:
            out.extend(header)
        seq = b"".join(seq_parts).translate(COMP_TRANS)[::-1]
        for i in range(0, len(seq), 60):
            out.extend(seq[i : i + 60])
            out.append(10)

    for line in data.splitlines(keepends=True):
        if line.startswith(b">"):
            flush()
            header = line
            seq_parts = []
        else:
            seq_parts.append(line.rstrip(b"\r\n"))
    flush()
    return bytes(out)


def main() -> None:
    data = sys.stdin.buffer.read()
    sys.stdout.buffer.write(solve(data))


if __name__ == "__main__":
    main()
