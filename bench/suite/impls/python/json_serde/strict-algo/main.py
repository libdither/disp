from __future__ import annotations

import os
import sys
import time

MASK64 = (1 << 64) - 1
FNV_OFFSET = 0xCBF29CE484222325
FNV_PRIME = 1099511628211

TAG_NULL = 0
TAG_BOOL = 1
TAG_INT = 2
TAG_STR = 3
TAG_ARR = 4
TAG_OBJ = 5

NULL_NODE = (TAG_NULL, None)
TRUE_NODE = (TAG_BOOL, True)
FALSE_NODE = (TAG_BOOL, False)

_ESC_MAP = {
    34: '"',
    92: "\\",
    47: "/",
    98: "\b",
    102: "\f",
    110: "\n",
    114: "\r",
    116: "\t",
}


def generate_json(n: int) -> bytes:
    parts: list[str] = ['{"items":[']
    append = parts.append
    for i in range(n):
        if i > 0:
            append(",")
        active = "true" if (i & 1) == 0 else "false"
        opt = "null" if (i % 5) == 0 else str((i * 17 + 3) % 1000)
        score = (i * 37 + 11) % 10000
        append(
            f'{{"id":{i},"active":{active},"name":"item_{i}",'
            f'"tags":[{i % 7},{(i + 1) % 7},{(i + 2) % 7}],'
            f'"meta":{{"score":{score},"opt":{opt}}}}}'
        )
    append(f'],"count":{n}}}')
    return "".join(parts).encode("ascii")


class Parser:
    __slots__ = ("data", "n", "pos")

    def __init__(self, data: bytes) -> None:
        self.data = data
        self.n = len(data)
        self.pos = 0

    def skip_ws(self) -> None:
        data = self.data
        n = self.n
        p = self.pos
        while p < n and data[p] in (32, 9, 10, 13):
            p += 1
        self.pos = p

    def parse(self):
        self.skip_ws()
        root = self.parse_value()
        self.skip_ws()
        if self.pos != self.n:
            raise ValueError(f"trailing bytes at {self.pos}")
        return root

    def parse_value(self):
        self.skip_ws()
        p = self.pos
        if p >= self.n:
            raise ValueError("unexpected EOF")
        c = self.data[p]
        if c == 123:  # '{'
            return self.parse_object()
        if c == 91:  # '['
            return self.parse_array()
        if c == 34:  # '"'
            return (TAG_STR, self.parse_string())
        if c == 116:  # 't'
            if self.data[p : p + 4] == b"true":
                self.pos = p + 4
                return TRUE_NODE
            raise ValueError(f"invalid literal at {p}")
        if c == 102:  # 'f'
            if self.data[p : p + 5] == b"false":
                self.pos = p + 5
                return FALSE_NODE
            raise ValueError(f"invalid literal at {p}")
        if c == 110:  # 'n'
            if self.data[p : p + 4] == b"null":
                self.pos = p + 4
                return NULL_NODE
            raise ValueError(f"invalid literal at {p}")
        if c == 45 or (48 <= c <= 57):
            return self.parse_int()
        raise ValueError(f"unexpected byte {c} at {p}")

    def parse_int(self):
        data = self.data
        n = self.n
        p = self.pos
        neg = False
        if data[p] == 45:
            neg = True
            p += 1
        if p >= n or not (48 <= data[p] <= 57):
            raise ValueError(f"invalid number at {p}")
        val = 0
        while p < n:
            d = data[p] - 48
            if d < 0 or d > 9:
                break
            val = val * 10 + d
            p += 1
        self.pos = p
        return (TAG_INT, -val if neg else val)

    def parse_string(self) -> str:
        data = self.data
        p = self.pos
        if p >= self.n or data[p] != 34:
            raise ValueError(f"expected '\"' at {p}")
        start = p + 1
        end = data.find(b'"', start)
        if end == -1:
            raise ValueError("unterminated string")
        bs = data.find(b"\\", start, end)
        if bs == -1:
            self.pos = end + 1
            return data[start:end].decode("ascii")
        return self.parse_escaped_string(start)

    def parse_escaped_string(self, start: int) -> str:
        data = self.data
        n = self.n
        p = start
        chars: list[str] = []
        while p < n:
            c = data[p]
            p += 1
            if c == 34:
                self.pos = p
                return "".join(chars)
            if c == 92:
                if p >= n:
                    raise ValueError("unterminated escape")
                esc = data[p]
                p += 1
                mapped = _ESC_MAP.get(esc)
                if mapped is not None:
                    chars.append(mapped)
                elif esc == 117:
                    if p + 4 > n:
                        raise ValueError("invalid unicode escape")
                    chars.append(chr(int(data[p : p + 4].decode("ascii"), 16)))
                    p += 4
                else:
                    raise ValueError(f"invalid escape {esc}")
            else:
                chars.append(chr(c))
        raise ValueError("unterminated string")

    def parse_array(self):
        self.pos += 1
        self.skip_ws()
        items = []
        if self.pos < self.n and self.data[self.pos] == 93:
            self.pos += 1
            return (TAG_ARR, items)
        while True:
            items.append(self.parse_value())
            self.skip_ws()
            if self.pos >= self.n:
                raise ValueError("unterminated array")
            c = self.data[self.pos]
            if c == 44:
                self.pos += 1
            elif c == 93:
                self.pos += 1
                return (TAG_ARR, items)
            else:
                raise ValueError(f"expected ',' or ']' at {self.pos}")

    def parse_object(self):
        self.pos += 1
        self.skip_ws()
        pairs = []
        if self.pos < self.n and self.data[self.pos] == 125:
            self.pos += 1
            return (TAG_OBJ, pairs)
        while True:
            self.skip_ws()
            k = self.parse_string()
            self.skip_ws()
            if self.pos >= self.n or self.data[self.pos] != 58:
                raise ValueError(f"expected ':' at {self.pos}")
            self.pos += 1
            v = self.parse_value()
            pairs.append((k, v))
            self.skip_ws()
            if self.pos >= self.n:
                raise ValueError("unterminated object")
            c = self.data[self.pos]
            if c == 44:
                self.pos += 1
            elif c == 125:
                self.pos += 1
                return (TAG_OBJ, pairs)
            else:
                raise ValueError(f"expected ',' or '}}' at {self.pos}")


def walk_ast(node) -> tuple[int, int]:
    tag, val = node
    if tag == TAG_INT:
        return 1, val
    if tag == TAG_ARR:
        cnt = 1
        total = 0
        for item in val:
            c, s = walk_ast(item)
            cnt += c
            total += s
        return cnt, total
    if tag == TAG_OBJ:
        cnt = 1
        total = 0
        for _, v in val:
            c, s = walk_ast(v)
            cnt += c
            total += s
        return cnt, total
    return 1, 0


def _escape_str(s: str) -> str:
    out: list[str] = ['"']
    for ch in s:
        o = ord(ch)
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif o == 8:
            out.append("\\b")
        elif o == 12:
            out.append("\\f")
        elif o == 10:
            out.append("\\n")
        elif o == 13:
            out.append("\\r")
        elif o == 9:
            out.append("\\t")
        elif o < 32:
            out.append(f"\\u{o:04x}")
        else:
            out.append(ch)
    out.append('"')
    return "".join(out)


def _write_str(s: str, out: list[str]) -> None:
    if '"' not in s and "\\" not in s and all(ord(ch) >= 32 for ch in s):
        out.append(f'"{s}"')
    else:
        out.append(_escape_str(s))


def serialize_ast(node, out: list[str]) -> None:
    tag, val = node
    if tag == TAG_NULL:
        out.append("null")
    elif tag == TAG_BOOL:
        out.append("true" if val else "false")
    elif tag == TAG_INT:
        out.append(str(val))
    elif tag == TAG_STR:
        _write_str(val, out)
    elif tag == TAG_ARR:
        out.append("[")
        for idx, item in enumerate(val):
            if idx > 0:
                out.append(",")
            serialize_ast(item, out)
        out.append("]")
    else:
        out.append("{")
        for idx, (k, v) in enumerate(val):
            if idx > 0:
                out.append(",")
            _write_str(k, out)
            out.append(":")
            serialize_ast(v, out)
        out.append("}")


def fnv1a_64(data: bytes) -> int:
    h = FNV_OFFSET
    prime = FNV_PRIME
    mask = MASK64
    for b in data:
        h = ((h ^ b) * prime) & mask
    return h


def solve(n: int) -> str:
    raw = generate_json(n)
    ast = Parser(raw).parse()
    node_count, int_sum = walk_ast(ast)

    out_parts: list[str] = []
    serialize_ast(ast, out_parts)
    reserialized = "".join(out_parts).encode("ascii")
    if reserialized != raw:
        raise ValueError("roundtrip mismatch")

    h = fnv1a_64(reserialized)
    return f"{len(reserialized)} {node_count} {int_sum & MASK64} {h:016x}\n"


def main() -> None:
    n = int(sys.argv[1]) if len(sys.argv) > 1 and sys.argv[1].strip() else 50
    raw_iters = os.environ.get("BENCH_ITERS", "")
    try:
        iters = int(raw_iters) if raw_iters else 0
    except ValueError:
        iters = 0
    if iters > 0:
        out = ""
        for _ in range(iters):
            t0 = time.perf_counter_ns()
            out = solve(n)
            dt = time.perf_counter_ns() - t0
            sys.stderr.write(f"ITER_NS {dt}\n")
        sys.stdout.write(out)
    else:
        sys.stdout.write(solve(n))


if __name__ == "__main__":
    main()
