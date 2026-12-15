"""Independent input and full-output encoders for the Disp tree ABI."""

from dataclasses import dataclass


@dataclass(frozen=True)
class Case:
    name: str
    group: str
    description: str
    checks: list  # [(argument tuple, expected tree)]
    workloads: list  # [(size, argument tuple, expected tree)]


def encode(tree):
    out = bytearray()
    work = [tree]
    while work:
        node = work.pop()
        if node is None:
            out.append(0)
        elif isinstance(node, tuple) and len(node) in (1, 2):
            out.append(len(node))
            work.extend(reversed(node))
        else:
            raise TypeError("expected a tree")
    return bytes(out)


def literal(x):
    if x is None:
        return "t"
    return "t(" + ",".join(map(literal, x)) + ")"


def sequence(values):
    result = None
    for value in reversed(list(values)):
        result = (value, result)
    return result


def nat(n):
    if n < 0:
        raise ValueError("expected a natural number")
    return sequence([None] * n)


def nats(values):
    return sequence(map(nat, values))


def unary(name, group, description, example, small, inputs, sizes=(32, 2048)):
    def pair(data):
        x, y = example(data)
        return (x,), y

    return Case(name, group, description, [pair(x) for x in small], [(n, *pair(inputs(n))) for n in sizes])
