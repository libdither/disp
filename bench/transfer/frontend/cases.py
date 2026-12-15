"""Exploratory reuse on the actual frontend and two new callers of the same definition."""

from trees import Case, nat, nats, sequence

GIVEN, BLOCK, GROUP, OTHER = (nats(map(ord, word)) for word in ("Given", "RawBlock", "ItemGroup", "Def"))


def module(n, depth):
    # A header has a name, a type field and a default field. The scanner
    # treats the payload as opaque. Tags and nested item lists are real.
    fields = [(nat(i % 7 + 1), (nat(i % 3), None)) for i in range(n)]
    items = None
    for i in range(0, n, depth):
        group = None
        for j, payload in enumerate(fields[i : i + depth]):
            suffix = ((GIVEN, payload), None)
            if group:
                group = ((GROUP if j % 2 else BLOCK, group), suffix)
            else:
                group = ((OTHER, None), suffix)
        items = ((BLOCK, group), items)
    expected = [p for i in reversed(range(0, n, depth)) for p in fields[i : i + depth]]
    return items, expected


def scanner(name, description, convert):
    def example(n, depth):
        items, headers = module(n, depth)
        return (items,), convert(headers)

    return Case(
        name,
        "frontend",
        description,
        [example(*size) for size in ((0, 1), (1, 1), (5, 3), (6, 6))],
        [
            (label, *example(n, depth))
            for label, n, depth in (("small", 8, 2), ("shallow", 192, 3), ("deep", 192, 192))
        ],
    )


def cases():
    return [
        scanner("headers", "Existing compiler header scanner", sequence),
        scanner(
            "priority", "Read scanned headers in reverse priority order", lambda xs: sequence(reversed(xs))
        ),
        scanner("arity", "Count scanned headers", lambda xs: nat(len(xs))),
    ]
