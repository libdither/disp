"""Generate checked Disp roots. Use 'python bench/antt/corpus.py fan:16 [leaf]' to inspect one."""

from __future__ import annotations

import argparse
import re
from dataclasses import dataclass
from pathlib import Path

HERE = Path(__file__).resolve().parent
PRELUDE = 'open use "lib/surface.disp"\n'
DEFAULT_CASES = ("fan:16", "copies:2", "nat", "list", "natconv:100", "treeconv:5", "forcetree:5")
DECL = re.compile(r"^(?:rec )?(\w+) :", re.MULTILINE)


@dataclass(frozen=True)
class Revision:
    source: str
    reject: str | None = None

    @property
    def members(self) -> list[str]:
        return DECL.findall(self.source)


def paired(items: list[str], constructor: str) -> str:
    """A balanced product keeps syntax depth logarithmic without adding intermediate declarations."""
    if len(items) == 1:
        return items[0]
    mid = len(items) // 2
    return f"{constructor}({paired(items[:mid], constructor)}, {paired(items[mid:], constructor)})"


def fan(width: int) -> dict[str, Revision]:
    recur = "succ(fan_add(nat_pred(a), b))"
    add = ("rec fan_add : {a : Nat, b : Nat} -> Nat :=>\n"
           f"\tif (is_zero(a)) {{ b }} else {{ {recur} }}\n")

    # Named functions keep distinct certificates even though all their results are qed.
    def step(i: int, claim: str = "Eq(fan_add(2, 1), 3)") -> str:
        return f"step{i} : {{x : Nat}} -> {claim} := {{_x}} => qed\n"

    mid = width // 2
    fields = [f"Eq(step{i}(0), qed)" for i in range(width)]
    proofs = ["qed"] * width
    prefix = PRELUDE + add + "".join(map(step, range(width)))

    def join(field: str, proof: str = "qed") -> str:
        types, values = fields.copy(), proofs.copy()
        types[mid], values[mid] = field, proof
        return f"join : {paired(types, 'Pair')} := {paired(values, '')}\n"

    base = prefix + join(fields[mid])
    general = "Eq(fan_add(2, succ(x)), succ(succ(succ(x))))"
    wrong = "Eq(fan_add(2, 1), 4)"
    return {
        "base": Revision(base),
        "append": Revision(base + step(width)),
        "leaf": Revision(base.replace(step(mid), step(mid, general))),
        "shared": Revision(base.replace(recur, "fan_add(nat_pred(a), succ(b))")),
        "join": Revision(prefix + join(f"{{x : Nat}} -> Eq(step{mid}(x), qed)", "{_x} => qed")),
        "bad-append": Revision(base + step(width, wrong), f"step{width}"),
        "bad-leaf": Revision(base.replace(step(mid), step(mid, wrong)), f"step{mid}"),
        # Still a well-typed function. The unchanged users must notice its new result.
        "bad-shared": Revision(base.replace(recur, "fan_add(nat_pred(a), b)"), "step0"),
        "bad-join": Revision(prefix + join(f"Eq(step{mid}(0), 1)"), "join"),
    }


def laws(nat_only: bool, copies: int) -> dict[str, Revision]:
    block = (HERE / "Nat.disp").read_text().removeprefix(PRELUDE)
    if not nat_only:
        block += (HERE / "List.disp").read_text().removeprefix(PRELUDE + 'open use "Nat.disp"\n')
    # Only this closed family of declarations is renamed. No general Disp lexer is needed.
    names = set(DECL.findall(block))

    def copy(i: int) -> str:
        return re.sub(r"\b\w+\b", lambda m: f"{m[0]}_c{i}" if m[0] in names else m[0], block)

    src = PRELUDE + block + "".join(copy(i) for i in range(1, copies))
    last = "n_product" if nat_only else "l_sum"
    if copies > 1:
        last += f"_c{copies - 1}"
    number = 32 if nat_only else 66
    head, sep, tail = src.rpartition(f", {number}) := qed")
    if not sep or tail.strip():
        raise ValueError("missing final arithmetic check")
    return {"base": Revision(src), "bad": Revision(f"{head}, {number + 1}) := qed{tail}", last)}


DISP_MATH = {1: "c_one", 2: "c_two", 3: "c_three", 5: "c_five", 10: "c_ten", "alt": "c_ten_alt",
             "mul": "c_mul({}, {})", "add": "c_add({}, {})"}


def numeral(n: int, alternate: bool, syntax=DISP_MATH) -> str:
    """Small compositions, with the two factorizations of ten used in the upstream cases."""
    def term(k: int, alt: bool = False) -> str:
        return numeral(k, alt, syntax)

    ten = syntax["alt" if alternate else 10]
    add, mul = syntax["add"].format, syntax["mul"].format
    if n == 10:
        return ten
    if n > 10:
        q, r = divmod(n, 10)
        multiple = ten if q == 1 else mul(term(q, alternate), ten)
        return add(multiple, term(r)) if r else multiple
    if not alternate and n in (1, 2, 3, 5):
        return syntax[n]
    if n == 1:
        return mul(syntax[1], syntax[1])
    a, b = n // 2, n - n // 2
    return add(term(b, True), term(a)) if alternate else add(term(a), term(b))


def conversion(kind: str, size: int) -> dict[str, Revision]:
    prefix = (HERE / "Church.disp").read_text() + "\n"
    prefix += f"c_left : ChurchNat := {numeral(size, False)}\n"
    if kind != "forcetree":
        prefix += f"c_right : ChurchNat := {numeral(size, True)}\n"
    if kind == "natconv":
        args = "A : Type_2, s : A -> A, z : A"
        lhs, rhs, bad = "c_left(A, s, z)", "c_right(A, s, z)", "s(c_right(A, s, z))"
    elif kind == "treeconv":
        args = "T : Type_1, node : T -> T -> T, leaf : T"
        lhs, rhs, bad = "c_full(c_left, T, node, leaf)", "c_full(c_right, T, node, leaf)", "leaf"
    else:
        args = "B : Type_0, yes : B, no : B"
        lhs = "c_force(c_full(c_left), B, yes, no)"
        rhs, bad = "c_true(B, yes, no)", "c_false(B, yes, no)"

    def proof(right: str) -> str:
        return f"{prefix}{kind} : {{{args}}} ->\n\tEq({lhs}, {right}) :=> qed\n"

    return {"base": Revision(proof(rhs)), "bad": Revision(proof(bad), kind)}


def revisions(case: str) -> dict[str, Revision]:
    if case in ("nat", "list"):
        return laws(case == "nat", 1)
    match = re.fullmatch(r"(fan|copies|natconv|treeconv|forcetree):([1-9][0-9]*)", case)
    if not match:
        raise ValueError(f"invalid case {case!r}, e.g. {', '.join(DEFAULT_CASES)}")
    kind, n = match[1], int(match[2])
    if kind == "fan":
        return fan(n)
    if kind == "copies":
        return laws(False, n)
    return conversion(kind, n)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("case")
    parser.add_argument("edit", nargs="?", default="base")
    args = parser.parse_args()
    try:
        cases = revisions(args.case)
    except ValueError as error:
        parser.error(str(error))
    if args.edit not in cases:
        parser.error(f"choose one of {', '.join(cases)}")
    print(cases[args.edit].source, end="")
