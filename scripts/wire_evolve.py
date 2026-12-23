#!/usr/bin/env python
"""Run the wire studies and check their receipts locally with the Disp kernel."""

import argparse
import ast
from concurrent.futures import ThreadPoolExecutor
from functools import cache
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import tempfile
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[1]
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")
PROOFS = {
    "TripleX": ("triple_x", 1),
    "FiveX": ("five_x", 1),
    "AvgCarryless": ("avg_floor_carryless", 2),
    "CarrySave": ("add_via_xor_and", 2),
    "IsolatePlusClear": ("isolate_plus_clear", 1),
}


def require(condition, message):
    if not condition:
        raise RuntimeError(message)


def run(command, seconds=600, stdin=None):
    try:
        result = subprocess.run(command, cwd=ROOT, text=True, capture_output=True, timeout=seconds, input=stdin)
    except (OSError, subprocess.TimeoutExpired) as error:
        raise RuntimeError(f"could not run {command[0]}: {error}") from error
    require(result.returncode == 0,
            f"{shlex.join(command)} failed ({result.returncode})\n{result.stdout}\n{result.stderr}")
    return result.stdout


def run_local(command, seconds=600, stdin=None):
    env = ["env", "DISP_MEM_MAX=4G", "DISP_SWAP_MAX=256M", f"DISP_TIMEOUT={seconds}"]
    return run([*env, str(ROOT / "scripts/capped.sh"), *command], seconds + 30, stdin)


def benchmark(args, host, *flags, archive=None):
    command = [
        "cargo", "run", "--quiet", "--locked", "--release",
        "--manifest-path", "boot/disp-boot/Cargo.toml", "--bin", "disp-boot", "--", *flags,
    ]
    stdin = None
    if archive is not None:
        command.append("--archive-json=-")
        stdin = json.dumps(archive)
    if args.threads:
        command.append(f"--threads={args.threads}")
    if host:
        require(not host.startswith("-"), "invalid remote host")
        remote = 'export PATH="$HOME/.cargo/bin:$PATH" && ' + shlex.join(command)
        if args.remote_dir:
            remote = f"cd {shlex.quote(args.remote_dir)} && {remote}"
        if stdin is not None:
            remote = f"printf %s {shlex.quote(stdin)} | ({remote})"
            stdin = None
        output = run([*shlex.split(args.remote_cmd), host, remote], stdin=stdin)
    else:
        output = run_local(command, stdin=stdin)
    try:
        data = json.loads(output)
    except ValueError as error:
        raise RuntimeError("expected a single JSON report") from error
    require(isinstance(data, dict), "missing benchmark report")
    return data


def imports(*modules):
    lines = []
    for module in modules:
        raw = module.startswith("raw ")
        path = ROOT / "lib" / module.removeprefix("raw ")
        require(path.is_file(), f"missing {path}")
        lines.append(f'open use {"raw " if raw else ""}"{path}"')
    return lines


def parse(source, limit=8192):
    require(isinstance(source, str) and len(source) <= limit, "invalid expression")
    try:
        return ast.parse(source, mode="eval").body
    except (SyntaxError, ValueError, RecursionError) as error:
        raise RuntimeError("malformed constructor tree") from error


def tag(node, family):
    require(isinstance(node, ast.Attribute) and isinstance(node.value, ast.Name)
            and node.value.id == family, f"expected {family} constructor")
    return node.attr


def tree(source, family, arity):
    """Decode only the allowed constructors and their exact arities."""
    constants, variable, unary, binary = {
        "WExpr": ({"WZero"}, "WVar", set(), {"WAdd"}),
        "ShiftExpr": ({"SZero"}, "SAtom", {"SShl1"}, {"SAdd"}),
        "BitExpr": ({"BZero", "BOne"}, "BVar", {"BNot", "BNeg", "BShl1", "BShr1"},
                    {"BAdd", "BSub", "BXor", "BAnd", "BOr"}),
    }[family]

    def decode(node):
        if not isinstance(node, ast.Call):
            name = tag(node, family)
            require(name in constants, "invalid constant")
            return (name,)
        name = tag(node.func, family)
        require(not node.keywords, "invalid keyword argument")
        if name == variable:
            require(len(node.args) == 1 and isinstance(node.args[0], ast.Constant), "invalid variable")
            index = node.args[0].value
            require(type(index) is int and 0 <= index < arity, "variable out of range")
            return (name, index)
        require((name in unary and len(node.args) == 1) or (name in binary and len(node.args) == 2),
                "invalid operator or arity")
        return (name, *map(decode, node.args))

    return decode(parse(source))


def emit(e):
    if isinstance(e, int):
        return str(e)
    family = {"B": "BitExpr", "W": "WExpr", "S": "ShiftExpr"}[e[0][0]]
    args = f"({', '.join(map(emit, e[1:]))})" if len(e) > 1 else ""
    return f"{family}.{e[0]}{args}"


def expression(source, family, arity):
    return emit(tree(source, family, arity))


def replay_trace(source, initial, expected, shift=False):
    family, prefix = ("Shift", "S") if shift else ("W", "")
    add, zero = ("SAdd", ("SZero",)) if shift else ("WAdd", ("WZero",))

    def rewrite(e, path, rule):
        if path:
            direction = path[0]
            if e[0] == add and direction in ("Left", "Right"):
                if direction == "Left":
                    return (add, rewrite(e[1], path[1:], rule), e[2])
                return (add, e[1], rewrite(e[2], path[1:], rule))
            if e[0] == "SShl1" and direction == "Arg":
                return ("SShl1", rewrite(e[1], path[1:], rule))
            raise RuntimeError("invalid rewrite path")
        if e[0] == "SShl1" and rule == "Shl1ToAdd":
            return (add, e[1], e[1])
        require(e[0] == add, "expected addition")
        a, b = e[1:]
        if rule == "Comm":
            return (add, b, a)
        if rule == "AssocR" and a[0] == add:
            return (add, a[1], (add, a[2], b))
        if rule == "AssocL" and b[0] == add:
            return (add, (add, a, b[1]), b[2])
        if rule == "ZeroL" and a == zero:
            return b
        if rule == "ZeroR" and b == zero:
            return a
        if shift and rule == "AddToShl1" and a == b:
            return ("SShl1", a)
        raise RuntimeError("invalid rewrite rule")

    def member(node, kind):
        name = tag(node, family + kind)
        require(name.startswith(prefix), "invalid trace constructor")
        return name[len(prefix):]

    steps = parse(source, 131072)
    require(isinstance(steps, ast.List) and len(steps.elts) <= 512, "invalid step list")
    current = initial
    for step in steps.elts:
        require(isinstance(step, ast.Call) and tag(step.func, family + "Step") == "new"
                and not step.keywords and len(step.args) == 2
                and isinstance(step.args[0], ast.List), "invalid step")
        path = [member(d, "Dir") for d in step.args[0].elts]
        current = rewrite(current, path, member(step.args[1], "Rule"))
    require(current == expected and ast.unparse(steps) == source, "trace mismatch")
    return source


def wexpr_metrics(e):
    if isinstance(e, str):
        e = tree(e, "WExpr", 12)
    if e[0] != "WAdd":
        return 1, 0, 1
    ln, ls, _ = wexpr_metrics(e[1])
    rn, rs, _ = wexpr_metrics(e[2])
    nodes, span = 1 + ln + rn, 1 + max(ls, rs)
    return nodes, span, nodes + 4 * span


STUDY_SALT = 0x5000_0000


def expected_study_cohorts():
    """Independently regenerate the exact alpha-unique study train/held-out/check cohorts."""
    mask = (1 << 64) - 1

    def next_u64(state):
        state[0] = (state[0] + 0x9E3779B97F4A7C15) & mask
        z = state[0]
        z = ((z ^ (z >> 30)) * 0xBF58476D1CE4E5B9) & mask
        z = ((z ^ (z >> 27)) * 0x94D049BB133111EB) & mask
        return (z ^ (z >> 31)) & mask

    def alpha_shape(e):
        mapping = {}

        def go(node):
            kind = node[0]
            if kind == "zero":
                return ("zero",)
            if kind == "var":
                v = node[1]
                if v not in mapping:
                    mapping[v] = len(mapping)
                return ("var", mapping[v])
            return ("add", go(node[1]), go(node[2]))

        return go(e)

    def to_disp(node):
        kind = node[0]
        if kind == "zero":
            return "WExpr.WZero"
        if kind == "var":
            return f"WExpr.WVar({node[1]})"
        return f"WExpr.WAdd({to_disp(node[1])}, {to_disp(node[2])})"

    def gen(seed, count, shifted, used):
        st = [seed]

        def idx(n):
            return next_u64(st) % n

        def tree(vs, shape, noise):
            if len(vs) == 1:
                e = ("var", vs[0])
            else:
                split = len(vs) - 1 if shape == 0 else (1 if shape == 1 else 1 + idx(len(vs) - 1))
                e = ("add", tree(vs[:split], shape, noise), tree(vs[split:], shape, noise))
            r = idx(noise)
            if r == 0:
                return ("add", ("zero",), e)
            if r == 1:
                return ("add", e, ("zero",))
            return e

        out = []
        while len(out) < count:
            arity = (9 if shifted else 6) + idx(4)
            vs = list(range(arity))
            for i in range(arity - 1, 0, -1):
                j = idx(i + 1)
                vs[i], vs[j] = vs[j], vs[i]
            shape = idx(3)
            e = tree(vs, shape, 6 if shifted else 10)
            sh = alpha_shape(e)
            if sh not in used:
                used.add(sh)
                out.append((f"w{seed}_{len(out)}_n{arity}", to_disp(e)))
        return out

    used = set()
    train_by_gen, heldout_by_gen = {}, {}
    for g in range(1, 6):
        shifted = g == 5
        train_by_gen[g] = gen(STUDY_SALT + 2 * g, 24, shifted, used)
        heldout_by_gen[g] = gen(STUDY_SALT + 2 * g + 1, 24, shifted, used)
    stop_tasks = gen(STUDY_SALT, 10, False, used)
    rollback_tasks = gen(STUDY_SALT + 1, 10, False, used)
    return train_by_gen, heldout_by_gen, stop_tasks, rollback_tasks


def count(row, key, minimum=0):
    value = row.get(key)
    require(type(value) is int and value >= minimum, f"invalid {key}")
    return value


def mutations_for(inc, gen):
    rules = inc["rules"]
    specs = [
        ("toggle_cleanup", {"cleanup": not inc["cleanup"]}),
        ("toggle_balance", {"balance": not inc["balance"]}),
        ("zero_assoc", {"rules": ("ZeroR", "ZeroL", "AssocR", "AssocL")}),
        ("assoc_zero", {"rules": ("AssocR", "AssocL", "ZeroR", "ZeroL")}),
        ("drop_comm", {"rules": tuple(r for r in rules if r != "Comm")})
        if "Comm" in rules else ("add_comm", {"rules": (*rules, "Comm")}),
        *((f"beam{n}", {"beam": n}) for n in (2, 4, 8, 16, 48)),
        *((f"depth{n}", {"depth": n}) for n in (8, 16, 24)),
        ("raise_span_w", {"weight": 4}),
    ]
    out = []
    for label, patch in specs:
        if (inc | patch) != inc:
            out.append(dict(inc, name=f"g{gen}:{label}", **patch))
    return out


def mutation(inc, name, gen):
    if name == inc["name"]:
        return inc
    for cand in mutations_for(inc, gen):
        if cand["name"] == name:
            return cand
    raise RuntimeError("invalid policy mutation")


def eval_policy_cohort(cohort, policy, budget=40):
    best_cost = moves = expansions = 0
    artifacts = []
    for _, expr_str in cohort:
        best, expanded, checked = heldout_search(tree(expr_str, "WExpr", 12), policy, budget=budget)
        best_cost += wexpr_metrics(best)[2]
        expansions += expanded
        moves += checked
        artifacts.append(best)
    return best_cost, moves + expansions, artifacts


def gate_kind(inc, cand, horizon):
    inc_cost, inc_work, inc_art = inc
    cand_cost, cand_work, cand_art = cand
    inc_life = inc_work + horizon * inc_cost
    cand_life = cand_work + horizon * cand_cost
    if cand_cost < inc_cost and cand_life < inc_life:
        return "target"
    if cand_art == inc_art and cand_life < inc_life:
        return "discovery"
    return "rejected"


def select_training_candidate(inc, train, gen, horizon):
    mid = len(train) // 2
    folds = (train[:mid], train[mid:])
    work = 0

    def evaluate(policy):
        nonlocal work
        per_fold = [eval_policy_cohort(fold, policy) for fold in folds]
        pooled = (
            sum(f[0] for f in per_fold),
            sum(f[1] for f in per_fold),
            [a for f in per_fold for a in f[2]],
        )
        work += pooled[1]
        return per_fold, pooled

    base_folds, base_pooled = evaluate(inc)
    best_key = None
    winner = inc
    for cand in mutations_for(inc, gen):
        cand_folds, cand_pooled = evaluate(cand)
        if gate_kind(base_pooled, cand_pooled, horizon) == "rejected":
            continue
        worst = 1.0
        ok = True
        for bf, cf in zip(base_folds, cand_folds):
            if cf[0] > bf[0]:
                ok = False
                break
            before = bf[1] + horizon * bf[0]
            after = cf[1] + horizon * cf[0]
            if after > before:
                ok = False
                break
            worst = min(worst, (before - after) / max(before, 1))
        if not ok:
            continue
        cand_life = cand_pooled[1] + horizon * cand_pooled[0]
        key = (-worst, cand_life, cand_pooled[0], cand["name"])
        if best_key is None or key < best_key:
            best_key = key
            winner = cand
    return winner, work


def heldout_search(initial, policy, budget=40):
    """Recompute the deterministic search independently, including all duplicate moves."""
    def moves(e, rules):
        if e[0] != "WAdd":
            return
        _, l, r = e
        for rule in rules:
            if rule == "Comm":
                yield ("WAdd", r, l)
            elif rule == "ZeroL" and l == ("WZero",):
                yield r
            elif rule == "ZeroR" and r == ("WZero",):
                yield l
            elif rule == "AssocR" and l[0] == "WAdd":
                yield ("WAdd", l[1], ("WAdd", l[2], r))
            elif rule == "AssocL" and r[0] == "WAdd":
                yield ("WAdd", ("WAdd", l, r[1]), r[2])
        for new in moves(l, rules):
            yield ("WAdd", new, r)
        for new in moves(r, rules):
            yield ("WAdd", l, new)

    @cache
    def features(e):
        if e[0] != "WAdd":
            return 1, 0, 0, 0
        ln, ls, lt, li = features(e[1])
        rn, rs, rt, ri = features(e[2])
        span = 1 + max(ls, rs)
        return 1 + ln + rn, span, span + lt + rt, abs(ls - rs) + li + ri

    def score(e):
        nodes, span, total, _ = features(e)
        return nodes + 4 * span, total

    def guide(e):
        nodes, span, _, imbalance = features(e)
        return nodes + policy["weight"] * span, imbalance if policy["balance"] else 0

    expansions = checked = 0
    best = initial
    if policy["cleanup"]:
        zeros = [r for r in policy["rules"] if r.startswith("Zero")]
        while zeros and expansions < budget:
            expansions += 1
            choices = list(moves(best, zeros))
            checked += len(choices)
            if not choices:
                break
            best = choices[0]

    frontier = [best]
    seen = {initial, best}
    for _ in range(policy["depth"]):
        if not frontier or expansions == budget:
            break
        layer = []
        for current in frontier[:budget - expansions]:
            expansions += 1
            for nxt in moves(current, policy["rules"]):
                checked += 1
                if nxt not in seen:
                    seen.add(nxt)
                    if score(nxt) < score(best):
                        best = nxt
                    layer.append(nxt)
        frontier = sorted(layer, key=guide)[:policy["beam"]]
    features.cache_clear()
    return best, expansions, checked


def verify_side(row, side, cohort, horizon, policy):
    deliveries = row.get(f"{side}_deliveries")
    require(isinstance(deliveries, list) and len(deliveries) == len(cohort), "missing deliveries")
    initial_cost = best_cost = moves = expansions = 0
    artifacts = []
    for item, (task, expected) in zip(deliveries, cohort):
        require(isinstance(item, dict) and item.get("task") == task, "wrong held-out task")
        initial = tree(item.get("initial_disp"), "WExpr", 12)
        best = tree(item.get("best_disp"), "WExpr", 12)
        require(emit(initial) == expected, f"wrong input for {task}")
        replay_trace(item.get("trace_disp"), initial, best)
        before, after = wexpr_metrics(initial)[2], wexpr_metrics(best)[2]
        require(count(item, "initial_cost") == before and count(item, "best_cost") == after
                and after <= before, f"cost mismatch for {task}")
        initial_cost += before
        best_cost += after
        found, expanded, checked = heldout_search(initial, policy)
        require(found == best and count(item, "expansions") == expanded
                and count(item, "moves_checked") == checked, f"search mismatch for {task}")
        expansions += expanded
        moves += checked
        artifacts.append(best)
    metrics = row.get(side)
    require(isinstance(metrics, dict) and metrics.get("all_replays_ok") is True, "missing replay")
    count(metrics, "wall_ns")
    if metrics.get("worker_cpu_ns") is not None:
        count(metrics, "worker_cpu_ns")
    work = moves + expansions
    lifetime = work + horizon * best_cost
    for key, value in (("total_initial_cost", initial_cost), ("total_best_cost", best_cost),
                       ("total_moves", moves), ("total_expansions", expansions),
                       ("ready_work", work), ("proxy_lifetime", lifetime)):
        require(count(metrics, key) == value, f"{side}.{key} mismatch")
    require(count(row, f"{side}_cost") == best_cost, f"{side} aggregate mismatch")
    return best_cost, lifetime, artifacts


def replay_tests(study):
    lines = imports("surface.disp", "raw option.disp", "wire/word_laws.disp", "wire/search.disp")
    lines.append("let env := {i} => (is_zero(i), i == 1)")
    track = study.get("track_a_cold_policy")
    require(isinstance(track, dict), "missing policy report")
    for key, value in (("generations", 5), ("seed_salt", STUDY_SALT), ("train_count", 24),
                       ("heldout_count", 24), ("unique_tasks", 260), ("horizon_h", 2000),
                       ("budget_expansions", 40)):
        require(count(track, key) == value, f"unexpected {key}")
    history = track.get("history")
    require(isinstance(history, list) and len(history) == 5, "incomplete study history")
    train_cohorts, cohorts, stop_tasks, rollback_tasks = expected_study_cohorts()
    promotions = streak = longest = train_work = tests = 0
    incumbent = dict(name="baseline", cleanup=False, balance=False, beam=32, depth=10, weight=1,
                     rules=("Comm", "AssocL", "AssocR", "ZeroL", "ZeroR"))
    for gen, row in enumerate(history, 1):
        require(isinstance(row, dict) and count(row, "gen") == gen
                and row.get("shifted") is (gen == 5) and row.get("incumbent") == incumbent["name"]
                and isinstance(row.get("candidate"), str) and row.get("all_replays_ok") is True,
                "invalid generation")
        expected_cand, expected_work = select_training_candidate(
            incumbent, train_cohorts[gen], gen, track["horizon_h"]
        )
        require(row["candidate"] == expected_cand["name"],
                f"training selector mismatch in generation {gen}")
        require(count(row, "train_eval_work", 1) == expected_work,
                f"train_eval_work mismatch in generation {gen}")
        train_work += expected_work
        candidate = mutation(incumbent, row["candidate"], gen)
        inc = verify_side(row, "inc", cohorts[gen], track["horizon_h"], incumbent)
        cand = verify_side(row, "cand", cohorts[gen], track["horizon_h"], candidate)
        kind = "rejected"
        if cand[0] < inc[0] and cand[1] < inc[1]:
            kind = "target"
        elif cand[2] == inc[2] and cand[1] < inc[1]:
            kind = "discovery"
        promoted = kind != "rejected"
        require(row.get("kind") == kind and row.get("promoted") is promoted,
                f"promotion mismatch for generation {gen}")
        promotions += promoted
        streak = streak + 1 if promoted else 0
        longest = max(streak, longest)
        require(count(row, "current_streak") == streak, "wrong streak")
        require(row.get("promoted_deliveries") == (row["cand_deliveries"] if promoted else []),
                "wrong promoted receipts")
        if promoted:
            incumbent = candidate
            for item, (_, initial), best in zip(row["cand_deliveries"], cohorts[gen], cand[2]):
                i = tests // 2
                lines.extend([
                    f"let a{i} := {initial}",
                    f"let b{i} := {emit(best)}",
                    f"let t{i} := {item['trace_disp']}",
                    f"test wtrace_apply(a{i}, t{i}) = Some(b{i})",
                    f"test wtrace_sim_square(1, a{i}, t{i}, b{i}, qed, env) = qed",
                ])
                tests += 2
    for key, value in (("promotions", promotions), ("current_streak", streak),
                       ("max_consecutive_wins", longest), ("train_eval_work", train_work)):
        require(count(track, key) == value, f"wrong {key}")
    require(track.get("final_policy") == incumbent["name"], "wrong final policy")
    expensive = dict(incumbent, beam=64)
    stop_ok = gate_kind(
        eval_policy_cohort(stop_tasks, incumbent, budget=40),
        eval_policy_cohort(stop_tasks, expensive, budget=320),
        0,
    ) == "rejected"
    regressed = dict(incumbent, rules=("Comm",), cleanup=False)
    rollback_ok = gate_kind(
        eval_policy_cohort(rollback_tasks, incumbent, budget=40),
        eval_policy_cohort(rollback_tasks, regressed, budget=40),
        track["horizon_h"],
    ) == "rejected"
    require(track.get("stop_rejected_expensive") is True and stop_ok
            and track.get("rollback_rejected_regression") is True and rollback_ok,
            "stop or rollback failed")
    return lines, tests


ARMS = ("brute", "cold", "warm")


def shift_references(gen):
    def atom(i):
        return ("SAtom", i)

    def times(k):
        return atom(0) if k == 1 else ("SAdd", atom(0), times(k - 1))

    return {
        1: {"triple_x": times(3), "isolate_lsb": atom(2), "clear_lsb": atom(1), "five_x": times(5)},
        2: {"gray_code": None, "six_x": times(6), "nine_x": times(9), "ten_x": times(10),
            "clear_two_lsbs": atom(3), "triple_plus_clear_lsb": ("SAdd", times(3), atom(1))},
        3: {"bitwise_nand": None, "eleven_x": times(11), "fifteen_x": times(15),
            "eighteen_x": times(18), "six_x_plus_isolate_lsb": ("SAdd", times(6), atom(2)),
            "nine_x_plus_clear_lsb": ("SAdd", times(9), atom(1)), "nine_x_xor_clear_lsb": None},
        4: {"logical_half_difference": None, "twenty_one_x": times(21),
            "twenty_seven_x": times(27), "thirty_x": times(30), "thirty_three_x": times(33),
            "fifteen_x_plus_clear_two_lsbs": ("SAdd", times(15), atom(3))},
    }[gen]


def expand_shift(e):
    def clear(x):
        return ("BAnd", x, ("BSub", x, ("BOne",)))

    if e[0] == "SAtom":
        x = ("BVar", 0)
        return (x, clear(x), ("BAnd", x, ("BNeg", x)), clear(clear(x)))[e[1]]
    op = {"SZero": "BZero", "SAdd": "BAdd", "SShl1": "BShl1"}[e[0]]
    return (op, *map(expand_shift, e[1:]))


MASK32 = 0xFFFFFFFF
EXAMPLE_INPUTS_1 = (
    0, 1, 2, 3, 4, 5, 7, 8, 15, 16, 31, 42, 0xFF, 0x100,
    0x55555555, 0xAAAAAAAA, 0x7FFFFFFF, 0x80000000, 0xFFFFFFFE, 0xFFFFFFFF,
)
EXAMPLE_INPUTS_2 = (
    (0, 0), (0, 1), (1, 0), (1, 1), (3, 5), (7, 2), (15, 15), (42, 17),
    (0x55555555, 0xAAAAAAAA), (0xAAAAAAAA, 0x55555555),
    (0x7FFFFFFF, 1), (0x80000000, 1), (0xFFFFFFFF, 0), (0xFFFFFFFF, 0xFFFFFFFF),
    (0, 0xFFFFFFFF), (0x12345678, 0x9ABCDEF0),
)
EXAMPLE_ORACLES = {
    "gray_code": lambda a: (a[0] ^ (a[0] >> 1)) & MASK32,
    "bitwise_nand": lambda a: (~(a[0] & a[1])) & MASK32,
    "nine_x_xor_clear_lsb": lambda a: (((a[0] * 9) & MASK32) ^ (a[0] & ((a[0] - 1) & MASK32))) & MASK32,
    "logical_half_difference": lambda a: ((a[0] - a[1]) & MASK32) >> 1,
}


def eval_bitexpr(e, args):
    op = e[0]
    if op == "BVar":
        return args[e[1]] & MASK32
    if op == "BZero":
        return 0
    if op == "BOne":
        return 1
    if op == "BNot":
        return (~eval_bitexpr(e[1], args)) & MASK32
    if op == "BNeg":
        return (-eval_bitexpr(e[1], args)) & MASK32
    if op == "BShl1":
        return (eval_bitexpr(e[1], args) << 1) & MASK32
    if op == "BShr1":
        return (eval_bitexpr(e[1], args) & MASK32) >> 1
    l, r = eval_bitexpr(e[1], args), eval_bitexpr(e[2], args)
    if op == "BAdd":
        return (l + r) & MASK32
    if op == "BSub":
        return (l - r) & MASK32
    if op == "BAnd":
        return l & r
    if op == "BOr":
        return l | r
    if op == "BXor":
        return l ^ r
    raise RuntimeError(f"unknown BitExpr op {op}")


def verify_bitexpr_oracle(name, arity, ref, bit):
    inputs = ((x,) for x in EXAMPLE_INPUTS_1) if arity == 1 else EXAMPLE_INPUTS_2
    if ref is not None:
        ref_bit = expand_shift(ref)
        for vals in inputs:
            require(eval_bitexpr(bit, vals) == eval_bitexpr(ref_bit, vals),
                    f"example oracle mismatch for {name} on {vals}")
    else:
        oracle = EXAMPLE_ORACLES[name]
        for vals in inputs:
            require(eval_bitexpr(bit, vals) == oracle(vals),
                    f"example oracle mismatch for {name} on {vals}")


def bit_size(e, library=()):
    if e[0] == "BVar" or e in library:
        return 1
    return 1 + sum(bit_size(child, library) for child in e[1:])


def shift_tests(report, gen, archive):
    refs = shift_references(gen)
    size, budget = (5 if gen == 1 else 6), (60000, 60000, 80000, 100000)[gen - 1]
    for key, value in (("gen", gen), ("total", len(refs)), ("lib_before", len(archive)),
                       ("max_size", size), ("budget", budget)):
        require(count(report, key) == value, f"Track B {key} mismatch")
    rows = report.get("results")
    require(isinstance(rows, list) and len(rows) == len(refs), "missing Track B results")
    library = {expand_shift(tree(s, "ShiftExpr", 4)) for s in archive}
    lines = imports("surface.disp", "raw option.disp", "wire/word_laws.disp", "wire/bit_proof.disp")
    lines.append("let env := {i} => (is_zero(i), i == 1)")
    tests = 0
    for row, (name, ref) in zip(rows, refs.items()):
        has_ref = ref is not None
        require(isinstance(row, dict) and row.get("spec") == name
                and row.get("has_shift_ref") is has_ref, f"wrong spec for {name}")
        arity = 2 if name in ("bitwise_nand", "logical_half_difference") else 1
        for arm in ARMS:
            item = row.get(arm)
            require(isinstance(item, dict) and item.get("has_shift_ref") is has_ref
                    and type(item.get("example_passed")) is bool and type(item.get("proof_produced")) is bool,
                    f"missing {arm} result for {name}")
            require(all(key in item for key in ("spec_disp", "impl_disp", "trace_disp", "bit_expr_disp",
                                                 "expanded_size", "compressed_size")), "incomplete receipt")
            if has_ref:
                require(item["spec_disp"] == emit(ref) and tree(item["spec_disp"], "ShiftExpr", 4) == ref,
                        f"wrong reference for {name}")
            else:
                require(item["spec_disp"] is None, "unexpected reference")
            tested = count(item, "candidates_tested", 1)
            opened = count(item, "open_obligations")
            proved = item["proof_produced"]
            require(opened + proved <= tested <= budget, "invalid candidate accounting")
            require((not proved and not opened) or (has_ref and item["example_passed"]),
                    "invalid proof status")
            if has_ref:
                require(item["example_passed"] == (proved or opened > 0), "missing proof or obligation")
            if item["example_passed"]:
                bit = tree(item["bit_expr_disp"], "BitExpr", arity)
                verify_bitexpr_oracle(name, arity, ref, bit)
                require(count(item, "expanded_size") == bit_size(bit)
                        and count(item, "compressed_size") == bit_size(bit, library if arm == "warm" else ())
                        <= size, "program size mismatch")
            else:
                require(all(item[key] is None for key in ("bit_expr_disp", "expanded_size", "compressed_size")),
                        "unexpected program")
            if not proved:
                require(item["impl_disp"] is None and item["trace_disp"] is None, "unexpected proof")
                continue
            impl = tree(item["impl_disp"], "ShiftExpr", 4)
            require(expand_shift(impl) == bit, f"wrong BitExpr for {name}")
            trace = replay_trace(item["trace_disp"], ref, impl, shift=True)
            i = tests // 2
            lines.extend([
                f"let a{i} := {emit(ref)}",
                f"let b{i} := {emit(impl)}",
                f"let t{i} := {trace}",
                f"test shift_trace_apply(a{i}, t{i}) = Some(b{i})",
                f"test shift_trace_sim_square(1, a{i}, t{i}, b{i}, qed, env) = qed",
            ])
            tests += 2
    for arm in ARMS:
        require(count(report, arm + "_cands") == sum(r[arm]["candidates_tested"] for r in rows)
                and count(report, arm + "_example_passed") == sum(r[arm]["example_passed"] for r in rows),
                "wrong synthesis totals")
    return lines, tests


def certify_generation(report, gen, archive):
    lines, tests = shift_tests(report, gen, archive)
    report["disp_certification"] = verify(f"shift{gen}", lines, tests)
    next_archive = list(archive)
    for arm in ARMS:
        certified = 0
        for row in report["results"]:
            item = row[arm]
            item["kernel_certified"] = item["proof_produced"]
            if item["kernel_certified"]:
                certified += 1
                if arm == "warm":
                    next_archive.append(expression(item["impl_disp"], "ShiftExpr", 4))
        report[arm + "_kernel_certified"] = certified
    report["lib_after"] = len(next_archive)
    return next_archive


def run_track_b(args):
    archive, history = [], []
    for gen in range(1, 5):
        report = benchmark(args, args.synth_host, "wire-track-b", f"--gen={gen}", archive=archive)
        archive = certify_generation(report, gen, archive)
        history.append(report)
    return history


def certificate_tests(synth):
    lines = imports("surface.disp", "raw option.disp", "wire/synth_cert.disp",
                    "raw x86/emit.disp", "raw x86/verify.disp", "raw gpu/ir.disp")
    cert = (ROOT / "lib/wire/synth_cert.disp").read_text()
    tags = re.findall(r"CertEntry\s*:=\s*\(SynthSpec\.(\w+),", cert)
    require(sorted(tags) == sorted(PROOFS), "certificate mapping is out of date")
    lines.extend([
        "let admitted := {s, e} => if let Some(entry) = admit_candidate(s, e) { true } else { false }",
        "let encoded := {e} => if let Some(code) = lower_bitexpr_x86(e) { x86_verify_encoded(code, x86_emit(code)) } else { false }",
        "let gpu_ok := {arity, e} => if let Some(kernel) = lower_bitexpr_gpu(arity, e) { gpu_validate_kernel(kernel) } else { false }",
    ])
    rows = synth.get("results")
    require(isinstance(rows, list) and all(isinstance(row, dict) and row.get("spec") for row in rows),
            "missing synthesis results")
    for tag, (name, arity) in PROOFS.items():
        matches = [row for row in rows if row.get("spec") == name]
        require(len(matches) == 1 and matches[0].get("cegis_solved") is True
                and matches[0].get("example_passed") is True, f"missing or unsolved {name}")
        expr = expression(matches[0].get("disp_expr"), "BitExpr", arity)
        lines.extend([
            f"let s_{name} := {expr}",
            f"test admitted(SynthSpec.{tag}, s_{name}) = true",
            f"test encoded(s_{name}) = true",
            f"test gpu_ok({arity}, s_{name}) = true",
        ])
    return lines, 3 * len(PROOFS)


def check_pass(output, path, expected):
    lines = [line for line in output.splitlines() if line.startswith("PASS ")]
    want = f"PASS {path} ({expected}/{expected})"
    require(expected > 0 and lines == [want], f"expected {want}, got {lines}")


def verify(name, lines, expected):
    require(DISP.is_file(), f"missing Disp executable {DISP}")
    with tempfile.TemporaryDirectory(prefix="wire-") as tmp:
        path = Path(tmp) / f"{name}.test.disp"
        path.write_text("\n".join(lines) + "\n")
        start = perf_counter_ns()
        output = run_local([str(DISP), "test", "--verify", "--profile", str(path)], seconds=1800)
        check_pass(output, path, expected)
        return {"tests_passed": expected, "wall_ns": perf_counter_ns() - start}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evolve-host")
    parser.add_argument("--synth-host")
    parser.add_argument("--remote-cmd", default="ssh", help="command accepting HOST COMMAND")
    parser.add_argument("--remote-dir", help="remote repository path, defaults to the login directory")
    parser.add_argument("--threads", type=int, help="workers per benchmark (default automatic)")
    args = parser.parse_args()
    if args.threads is not None and args.threads < 1:
        parser.error("--threads must be positive")
    start = perf_counter_ns()
    if args.evolve_host and args.synth_host and args.evolve_host != args.synth_host:
        with ThreadPoolExecutor(max_workers=2) as pool:
            f_study = pool.submit(benchmark, args, args.evolve_host, "wire-evolve-study")
            f_synth = pool.submit(benchmark, args, args.synth_host, "wire-synth", "--max-size=10", "--budget=500000")
            study, synth = f_study.result(), f_synth.result()
    else:
        study = benchmark(args, args.evolve_host, "wire-evolve-study")
        synth = benchmark(args, args.synth_host, "wire-synth", "--max-size=10", "--budget=500000")
    replay = replay_tests(study)
    study["track_b_certified_archive_synth"] = run_track_b(args)
    certs = certificate_tests(synth)
    replay_status = verify("replay", *replay) if replay[1] else {"tests_passed": 0, "wall_ns": 0}
    cert_status = verify("certificates", *certs)
    cert_status["certified_specs"] = [name for name, _ in PROOFS.values()]
    for row in synth["results"]:
        row["kernel_certified"] = row["spec"] in cert_status["certified_specs"]
    print(json.dumps({
        "total_wall_ns": perf_counter_ns() - start,
        "evolve_study": study, "synthesis": synth,
        "disp_replay": replay_status, "disp_certification": cert_status,
    }, indent=2))


if __name__ == "__main__":
    main()
