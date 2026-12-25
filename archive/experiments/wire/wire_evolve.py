#!/usr/bin/env python
"""Run the wire studies and check their receipts locally with the Disp kernel."""

import argparse
import ast
from concurrent.futures import ThreadPoolExecutor
from functools import cache
import json
import os
from pathlib import Path
import queue
import re
import shlex
import subprocess
import tempfile
import threading
from time import perf_counter_ns, sleep

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
MANIFEST = (HERE / "Cargo.toml").relative_to(ROOT)
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / "bin/disp")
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
        "--manifest-path", str(MANIFEST), "--", *flags,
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


def bit_references(gen):
    x = ("BVar", 0)

    def clear(e):
        return ("BAnd", e, ("BSub", e, ("BOne",)))

    atoms = (x, clear(x), ("BAnd", x, ("BNeg", x)), clear(clear(x)))

    def times(k):
        return x if k == 1 else ("BAdd", x, times(k - 1))

    return {
        1: {"triple_x": times(3), "isolate_lsb": atoms[2], "clear_lsb": atoms[1], "five_x": times(5)},
        2: {"gray_code": None, "six_x": times(6), "seven_x": times(7), "nine_x": times(9),
            "ten_x": times(10), "clear_two_lsbs": atoms[3], "triple_plus_clear_lsb": ("BAdd", times(3), atoms[1])},
        3: {"bitwise_nand": None, "eleven_x": times(11), "fifteen_x": times(15), "eighteen_x": times(18),
            "six_x_plus_isolate_lsb": ("BAdd", times(6), atoms[2]),
            "nine_x_plus_clear_lsb": ("BAdd", times(9), atoms[1]),
            "nine_x_xor_clear_lsb": ("BXor", times(9), atoms[1])},
        4: {"logical_half_difference": None, "twenty_one_x": times(21), "twenty_seven_x": times(27),
            "thirty_x": times(30), "thirty_one_x": times(31), "thirty_three_x": times(33),
            "fifteen_x_plus_clear_two_lsbs": ("BAdd", times(15), atoms[3])},
    }[gen]


TRACK_B_ATOMS = (
    ("BVar", 0),
    ("BAnd", ("BVar", 0), ("BSub", ("BVar", 0), ("BOne",))),
    ("BAnd", ("BVar", 0), ("BNeg", ("BVar", 0))),
    ("BAnd", ("BAnd", ("BVar", 0), ("BSub", ("BVar", 0), ("BOne",))),
     ("BSub", ("BAnd", ("BVar", 0), ("BSub", ("BVar", 0), ("BOne",))), ("BOne",))),
)

TRACK_B_ATOM_NAMES = (
    "bit_var0",
    "clear_lsb_expr",
    "isolate_lsb_expr",
    "clear_two_lsbs_expr",
)

TRACK_B_TIMES_SPECS = {
    3: "triple_x_spec",
    5: "five_x_spec",
    6: "six_x_spec",
    7: "seven_x_spec",
    9: "nine_x_spec",
    10: "ten_x_spec",
    11: "eleven_x_spec",
    15: "fifteen_x_spec",
    18: "eighteen_x_spec",
    21: "twenty_one_x_spec",
    27: "twenty_seven_x_spec",
    30: "thirty_x_spec",
    31: "thirty_one_x_spec",
    33: "thirty_three_x_spec",
}


def expand_shift_expr(e):
    """Expand a parsed `ShiftExpr` tuple using the fixed Track B atom table."""
    kind = e[0]
    if kind == "SAtom":
        require(0 <= e[1] < len(TRACK_B_ATOMS), "ShiftExpr atom out of Track B range")
        return TRACK_B_ATOMS[e[1]]
    if kind == "SZero":
        return ("BZero",)
    if kind == "SAdd":
        return ("BAdd", expand_shift_expr(e[1]), expand_shift_expr(e[2]))
    if kind == "SShl1":
        return ("BShl1", expand_shift_expr(e[1]))
    raise RuntimeError(f"unknown ShiftExpr {kind}")


def shift_atoms_used(e):
    kind = e[0]
    if kind == "SAtom":
        return {e[1]}
    if kind == "SZero":
        return set()
    if kind == "SShl1":
        return shift_atoms_used(e[1])
    if kind == "SAdd":
        return shift_atoms_used(e[1]) | shift_atoms_used(e[2])
    raise RuntimeError(f"unknown ShiftExpr {kind}")


def match_times_x(e):
    """Return `k >= 2` iff `e` is the canonical right-associated sum of `k` copies of `BVar(0)`."""
    k = 0
    cur = e
    while cur[0] == "BAdd" and cur[1] == ("BVar", 0):
        k += 1
        cur = cur[2]
    if k >= 1 and cur == ("BVar", 0):
        return k + 1
    return None


def compact_bit_ref(e):
    """Return a concise named `bit_specs.disp` / `bit_expr.disp` term equal to `e` when one exists."""
    if e in TRACK_B_ATOMS:
        return TRACK_B_ATOM_NAMES[TRACK_B_ATOMS.index(e)]
    k = match_times_x(e)
    if k is not None:
        return TRACK_B_TIMES_SPECS.get(k, f"times_x({k})")
    return None


class LinearProofBuilder:
    """Memoizes DAG-shared opaque `let rec` linear-weight lemmas for a Track B receipt module."""

    def __init__(self):
        self.decls = []
        self.needs_bit_cert = False
        self._expr_vars = {}
        self._lin_cache = {}
        self._times_cache = {}
        self._sub_cache = {}
        self._eq_cache = {}
        self._next_id = 0

    def _fresh(self, prefix):
        self._next_id += 1
        return f"{prefix}{self._next_id}"

    def _base_word(self, atom_idx):
        return "rho(0)" if atom_idx == 0 else f"bit_eval(d, rho, {TRACK_B_ATOM_NAMES[atom_idx]})"

    def _expr_let(self, bit_e):
        named = compact_bit_ref(bit_e)
        if named is not None:
            return named
        if bit_e in self._expr_vars:
            return self._expr_vars[bit_e]
        op = bit_e[0]
        if op in ("BAdd", "BSub", "BAnd", "BOr", "BXor"):
            rhs = f"BitExpr.{op}({self._expr_let(bit_e[1])}, {self._expr_let(bit_e[2])})"
        elif op in ("BNot", "BNeg", "BShl1", "BShr1"):
            rhs = f"BitExpr.{op}({self._expr_let(bit_e[1])})"
        else:
            rhs = emit(bit_e)
        name = self._fresh("e_")
        self.decls.append(f"let {name} : BitExpr := {rhs}")
        self._expr_vars[bit_e] = name
        return name

    def emit_shift_weight(self, s_expr, atom_idx, expr_ref=None):
        """Emit shared O(DAG-size) `Eq(bit_eval(d, rho, e), times_w(d, w, base))` lemma."""
        expanded = expand_shift_expr(s_expr)
        if atom_idx == 0:
            k = match_times_x(expanded)
            if k is not None:
                target = expr_ref if expr_ref is not None else compact_bit_ref(expanded)
                key = (target, k)
                if key not in self._times_cache:
                    lname = self._fresh("lt_")
                    self.decls.append(
                        f"let rec {lname} : {{d : Nat}} -> ({{rho : Nat -> Word(d)}} -> "
                        f"Eq(bit_eval(d, rho, {target}), times_w(d, {k}, rho(0)))) := "
                        f"{{d, rho}} => lin_times_x(d, rho, {k})"
                    )
                    self._times_cache[key] = lname
                return target, k, f"{self._times_cache[key]}(d, rho)"
        key = (atom_idx, s_expr)
        if key in self._lin_cache:
            evar, w, call = self._lin_cache[key]
            return evar, w, call
        base_w = self._base_word(atom_idx)
        kind = s_expr[0]
        if kind == "SZero":
            res = ("BitExpr.BZero", 0, f"lin_zero(d, rho, {base_w})")
        elif kind == "SAtom":
            require(s_expr[1] == atom_idx, "mixed atoms in single-atom linear derivation")
            if atom_idx == 0:
                res = ("bit_var0", 1, "lin_var0(d, rho)")
            else:
                aname = TRACK_B_ATOM_NAMES[atom_idx]
                res = (aname, 1, f"lin_atom(d, rho, {aname})")
        elif kind == "SShl1":
            avar, wa, acall = self.emit_shift_weight(s_expr[1], atom_idx)
            bit_e = ("BShl1", expand_shift_expr(s_expr[1]))
            evar = self._expr_vars.get(bit_e)
            if evar is None:
                evar = self._fresh("e_")
                self.decls.append(f"let {evar} : BitExpr := BitExpr.BShl1({avar})")
                self._expr_vars[bit_e] = evar
            w = 2 * wa
            lname = self._fresh("lw_")
            self.decls.append(
                f"let rec {lname} : {{d : Nat}} -> ({{rho : Nat -> Word(d)}} -> "
                f"Eq(bit_eval(d, rho, {evar}), times_w(d, {w}, {base_w}))) := "
                f"{{d, rho}} => lin_shl1(d, rho, {base_w}, {avar}, {wa}, {acall})"
            )
            res = (evar, w, f"{lname}(d, rho)")
        elif kind == "SAdd":
            avar, wa, acall = self.emit_shift_weight(s_expr[1], atom_idx)
            bvar, wb, bcall = self.emit_shift_weight(s_expr[2], atom_idx)
            bit_e = ("BAdd", expand_shift_expr(s_expr[1]), expand_shift_expr(s_expr[2]))
            evar = self._expr_vars.get(bit_e)
            if evar is None:
                evar = self._fresh("e_")
                self.decls.append(f"let {evar} : BitExpr := BitExpr.BAdd({avar}, {bvar})")
                self._expr_vars[bit_e] = evar
            w = wa + wb
            lname = self._fresh("lw_")
            self.decls.append(
                f"let rec {lname} : {{d : Nat}} -> ({{rho : Nat -> Word(d)}} -> "
                f"Eq(bit_eval(d, rho, {evar}), times_w(d, {w}, {base_w}))) := "
                f"{{d, rho}} => lin_add(d, rho, {base_w}, {avar}, {bvar}, {wa}, {wb}, {acall}, {bcall})"
            )
            res = (evar, w, f"{lname}(d, rho)")
        else:
            raise RuntimeError(f"unknown ShiftExpr {kind}")
        self._lin_cache[key] = res
        return res

    def _shift_weight_val(self, s_expr):
        kind = s_expr[0]
        if kind == "SZero":
            return 0
        if kind == "SAtom":
            return 1
        if kind == "SShl1":
            return 2 * self._shift_weight_val(s_expr[1])
        if kind == "SAdd":
            return self._shift_weight_val(s_expr[1]) + self._shift_weight_val(s_expr[2])
        raise RuntimeError(f"unknown ShiftExpr {kind}")

    def _single_atom_pair_match(self, a_shift, b_shift):
        atoms = shift_atoms_used(a_shift) | shift_atoms_used(b_shift)
        return len(atoms) <= 1 and self._shift_weight_val(a_shift) == self._shift_weight_val(b_shift)

    def _emit_shift_pair(self, a_shift, b_shift):
        a_bit = expand_shift_expr(a_shift)
        b_bit = expand_shift_expr(b_shift)
        a_ref = compact_bit_ref(a_bit)
        a_term = a_ref if a_ref is not None else self._expr_let(a_bit)
        if a_bit == b_bit:
            return a_term, a_term, f"bit_refl_sound(d, rho, {a_term})"
        res = self.emit_shift_eq(a_term, None, a_shift, b_shift, s_ref=a_ref)
        require(res is not None, "expected single-atom shift pair")
        b_term, pf = res
        return a_term, b_term, pf

    def emit_shift_eq(self, s_term, i_term, s_shift, i_shift, s_ref=None):
        atoms = shift_atoms_used(s_shift) | shift_atoms_used(i_shift)
        if len(atoms) > 1:
            if s_shift[0] == "SAdd" and i_shift[0] == "SAdd":
                sl, sr = s_shift[1], s_shift[2]
                il, ir = i_shift[1], i_shift[2]
                if self._single_atom_pair_match(sl, il) and self._single_atom_pair_match(sr, ir):
                    sl_t, il_t, lpf = self._emit_shift_pair(sl, il)
                    sr_t, ir_t, rpf = self._emit_shift_pair(sr, ir)
                    out_term = f"BitExpr.BAdd({il_t}, {ir_t})"
                    return out_term, f"bit_add_cong(d, rho, {sl_t}, {il_t}, {sr_t}, {ir_t}, {lpf}, {rpf})"
                if self._single_atom_pair_match(sl, ir) and self._single_atom_pair_match(sr, il):
                    sl_t, ir_t, lpf = self._emit_shift_pair(sl, ir)
                    sr_t, il_t, rpf = self._emit_shift_pair(sr, il)
                    out_term = f"BitExpr.BAdd({il_t}, {ir_t})"
                    return out_term, f"bit_add_swap(d, rho, {sl_t}, {ir_t}, {sr_t}, {il_t}, {lpf}, {rpf})"
            return None
        atom_idx = next(iter(atoms), 0)
        base_w = self._base_word(atom_idx)
        _, ws, hs_call = self.emit_shift_weight(s_shift, atom_idx, expr_ref=s_ref)
        ivar, wi, hi_call = self.emit_shift_weight(i_shift, atom_idx)
        require(ws == wi, f"BShift linear weight mismatch: {ws} vs {wi}")
        target_i = ivar
        key = ("shift", s_term, target_i, atom_idx, ws, hs_call, hi_call)
        if key not in self._eq_cache:
            pname = self._fresh("pf_")
            self.decls.append(
                f"let rec {pname} : {{d : Nat, rho : Nat -> Word(d)}} -> "
                f"Eq(bit_eval(d, rho, {s_term}), bit_eval(d, rho, {target_i})) :=> "
                f"lin_eq(d, rho, {base_w}, {s_term}, {target_i}, {ws}, {hs_call}, {hi_call})"
            )
            self._eq_cache[key] = pname
        return target_i, f"{self._eq_cache[key]}(d, rho)"

    def emit_sub_cancel_eq(self, s_term, i_term, sa, sx, s_p, s_ref=None):
        atoms = shift_atoms_used(sa) | shift_atoms_used(sx) | shift_atoms_used(s_p)
        if len(atoms) > 1:
            return None
        atom_idx = next(iter(atoms), 0)
        base_w = self._base_word(atom_idx)
        _, wk, hs_call = self.emit_shift_weight(sa, atom_idx, expr_ref=s_ref)
        pvar, wp, hp_call = self.emit_shift_weight(s_p, atom_idx)
        xvar, wn, hx_call = self.emit_shift_weight(sx, atom_idx)
        require(wp == wk + wn, f"BSubCancel linear weight mismatch: {wp} vs {wk} + {wn}")
        sub_bit = ("BSub", expand_shift_expr(s_p), expand_shift_expr(sx))
        sub_var = self._expr_vars.get(sub_bit)
        if sub_var is None:
            sub_var = self._fresh("e_")
            self.decls.append(f"let {sub_var} : BitExpr := BitExpr.BSub({pvar}, {xvar})")
            self._expr_vars[sub_bit] = sub_var
        sub_key = (atom_idx, sub_var, wk, wn)
        if sub_key not in self._sub_cache:
            sname = self._fresh("lsub_")
            self.decls.append(
                f"let rec {sname} : {{d : Nat}} -> ({{rho : Nat -> Word(d)}} -> "
                f"Eq(bit_eval(d, rho, {sub_var}), times_w(d, {wk}, {base_w}))) := "
                f"{{d, rho}} => lin_sub(d, rho, {base_w}, {pvar}, {xvar}, {wk}, {wn}, {hp_call}, {hx_call})"
            )
            self._sub_cache[sub_key] = sname
        hi_call = f"{self._sub_cache[sub_key]}(d, rho)"
        key = ("cancel", s_term, sub_var, atom_idx, wk, hs_call, hi_call)
        if key not in self._eq_cache:
            pname = self._fresh("pf_")
            self.decls.append(
                f"let rec {pname} : {{d : Nat, rho : Nat -> Word(d)}} -> "
                f"Eq(bit_eval(d, rho, {s_term}), bit_eval(d, rho, {sub_var})) :=> "
                f"lin_eq(d, rho, {base_w}, {s_term}, {sub_var}, {wk}, {hs_call}, {hi_call})"
            )
            self._eq_cache[key] = pname
        return sub_var, f"{self._eq_cache[key]}(d, rho)"


def parse_bit_cert(source, spec, impl, spec_ref=None, impl_ref=None, builder=None):
    """Whitelist-parse `BitCert` and compile it to `(impl_term, proof_expr)`."""
    def decode(node, s_expr, i_expr, depth=0, s_ref=None, i_ref=None):
        require(depth <= 16, "certificate nesting too deep")
        if s_ref is None:
            s_ref = compact_bit_ref(s_expr)
        s_term = s_ref if s_ref is not None else emit(s_expr)
        if not isinstance(node, ast.Call):
            name = tag(node, "BitCert")
            if name == "BRefl":
                require(s_expr == i_expr, "BRefl endpoint mismatch")
                return "BitCert.BRefl", s_term, f"bit_refl_sound(d, rho, {s_term})"
            if name in ("BXorComm", "BAndComm"):
                op = "BXor" if name == "BXorComm" else "BAnd"
                swap_fn = "bit_xor_swap" if name == "BXorComm" else "bit_and_swap"
                require(s_expr[0] == op and i_expr[0] == op and s_expr[1] == i_expr[2] and s_expr[2] == i_expr[1],
                        f"{name} endpoint mismatch")
                sl = compact_bit_ref(s_expr[1]) or emit(s_expr[1])
                sr = compact_bit_ref(s_expr[2]) or emit(s_expr[2])
                pf = (f"{swap_fn}(d, rho, {sl}, {sl}, {sr}, {sr}, "
                      f"bit_refl_sound(d, rho, {sl}), bit_refl_sound(d, rho, {sr}))")
                return f"BitCert.{name}", f"BitExpr.{op}({sr}, {sl})", pf
            raise RuntimeError(f"invalid nullary BitCert {name}")
        name = tag(node.func, "BitCert")
        require(not node.keywords, "invalid BitCert keyword argument")
        if name == "BShift":
            require(len(node.args) == 3, "invalid BShift arity")
            s = tree(ast.unparse(node.args[0]), "ShiftExpr", 4)
            i = tree(ast.unparse(node.args[1]), "ShiftExpr", 4)
            require(expand_shift_expr(s) == s_expr and expand_shift_expr(i) == i_expr, "BShift endpoint mismatch")
            steps = replay_trace(ast.unparse(node.args[2]), s, i, shift=True)
            canon = f"BitCert.BShift({emit(s)}, {emit(i)}, {steps})"
            if builder is not None:
                lin_res = builder.emit_shift_eq(s_term, i_ref, s, i, s_ref=s_ref)
                if lin_res is not None:
                    dag_i, lin_pf = lin_res
                    return canon, dag_i, lin_pf
                builder.needs_bit_cert = True
            i_term = i_ref if i_ref is not None else emit(i_expr)
            return canon, i_term, f"bit_trace_eq({s_term}, {i_term}, {emit(s)}, {emit(i)}, {steps}, qed, qed, qed, d, rho)"
        cong_ops = {
            "BAddCong": ("BAdd", "bit_add_cong"),
            "BSubCong": ("BSub", "bit_sub_cong"),
            "BXorCong": ("BXor", "bit_xor_cong"),
            "BAndCong": ("BAnd", "bit_and_cong"),
        }
        if name in cong_ops:
            require(len(node.args) == 2, f"invalid {name} arity")
            bop, cong_fn = cong_ops[name]
            require(s_expr[0] == bop and i_expr[0] == bop, f"{name} operator mismatch")
            sl_ref = compact_bit_ref(s_expr[1])
            sr_ref = compact_bit_ref(s_expr[2])
            lc, il_t, lpf = decode(node.args[0], s_expr[1], i_expr[1], depth + 1, s_ref=sl_ref)
            rc, ir_t, rpf = decode(node.args[1], s_expr[2], i_expr[2], depth + 1, s_ref=sr_ref)
            sl = sl_ref if sl_ref is not None else emit(s_expr[1])
            sr = sr_ref if sr_ref is not None else emit(s_expr[2])
            pf = f"{cong_fn}(d, rho, {sl}, {il_t}, {sr}, {ir_t}, {lpf}, {rpf})"
            return f"BitCert.{name}({lc}, {rc})", f"BitExpr.{bop}({il_t}, {ir_t})", pf
        if name == "BSubCancel":
            require(len(node.args) == 3, "invalid BSubCancel arity")
            p = tree(ast.unparse(node.args[0]), "BitExpr", 1)
            x = tree(ast.unparse(node.args[1]), "BitExpr", 1)
            require(i_expr == ("BSub", p, x), "BSubCancel target mismatch")
            child = node.args[2]
            require(isinstance(child, ast.Call) and tag(child.func, "BitCert") == "BShift"
                    and not child.keywords and len(child.args) == 3, "BSubCancel child must be BShift")
            s_add = tree(ast.unparse(child.args[0]), "ShiftExpr", 4)
            s_p = tree(ast.unparse(child.args[1]), "ShiftExpr", 4)
            require(s_add[0] == "SAdd", "BSubCancel shift source must be SAdd")
            sa, sx = s_add[1], s_add[2]
            require(expand_shift_expr(sa) == s_expr and expand_shift_expr(sx) == x
                    and expand_shift_expr(s_p) == p, "BSubCancel expansion mismatch")
            steps = replay_trace(ast.unparse(child.args[2]), s_add, s_p, shift=True)
            child_canon = f"BitCert.BShift({emit(s_add)}, {emit(s_p)}, {steps})"
            canon = f"BitCert.BSubCancel({emit(p)}, {emit(x)}, {child_canon})"
            if builder is not None:
                lin_res = builder.emit_sub_cancel_eq(s_term, i_ref, sa, sx, s_p, s_ref=s_ref)
                if lin_res is not None:
                    dag_i, lin_pf = lin_res
                    return canon, dag_i, lin_pf
                builder.needs_bit_cert = True
            i_term = i_ref if i_ref is not None else emit(i_expr)
            return canon, i_term, f"bit_cancel_eq({s_term}, {i_term}, {emit(sa)}, {emit(sx)}, {steps}, qed, qed, qed, d, rho)"
        raise RuntimeError(f"unknown BitCert constructor {name}")

    canonical, dag_impl, proof_expr = decode(parse(source, 131072), spec, impl, 0, spec_ref, impl_ref)
    require(canonical == source, "non-canonical BitCert representation")
    return dag_impl, proof_expr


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
        for vals in inputs:
            require(eval_bitexpr(bit, vals) == eval_bitexpr(ref, vals),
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


def bit_cert_tests(report, gen, archive):
    refs = bit_references(gen)
    size, budget = (5 if gen == 1 else 6), (60000, 60000, 80000, 100000)[gen - 1]
    for key, value in (("gen", gen), ("total", len(refs)), ("lib_before", len(archive)),
                       ("max_size", size), ("budget", budget)):
        require(count(report, key) == value, f"Track B {key} mismatch")
    rows = report.get("results")
    require(isinstance(rows, list) and len(rows) == len(refs), "missing Track B results")
    library = {tree(s, "BitExpr", 1) for s in archive}
    builder = LinearProofBuilder()
    cert_tests = []
    tests = 0
    seen_certs = {}
    for row, (name, ref) in zip(rows, refs.items()):
        has_ref = ref is not None
        require(isinstance(row, dict) and row.get("spec") == name
                and row.get("has_bit_ref") is has_ref, f"wrong spec for {name}")
        arity = 2 if name in ("bitwise_nand", "logical_half_difference") else 1
        for arm in ARMS:
            item = row.get(arm)
            require(isinstance(item, dict) and item.get("has_bit_ref") is has_ref
                    and type(item.get("example_passed")) is bool and type(item.get("proof_produced")) is bool,
                    f"missing {arm} result for {name}")
            require(all(key in item for key in ("spec_disp", "cert_disp", "bit_expr_disp",
                                                 "expanded_size", "compressed_size")), "incomplete receipt")
            if has_ref:
                require(item["spec_disp"] == emit(ref) and tree(item["spec_disp"], "BitExpr", 1) == ref,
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
                require(item["bit_expr_disp"] == emit(bit), f"noncanonical implementation for {name}")
                verify_bitexpr_oracle(name, arity, ref, bit)
                require(count(item, "expanded_size") == bit_size(bit)
                        and count(item, "compressed_size") == bit_size(bit, library if arm == "warm" else ())
                        <= size, "program size mismatch")
            else:
                require(all(item[key] is None for key in ("bit_expr_disp", "expanded_size", "compressed_size")),
                        "unexpected program")
            if not proved:
                require(item["cert_disp"] is None, "unexpected certificate")
                continue
            spec_sym = f"{name}_spec"
            impl_src = emit(bit)
            dedup_key = (spec_sym, impl_src, item["cert_disp"])
            if dedup_key not in seen_certs:
                cid = len(seen_certs)
                seen_certs[dedup_key] = cid
                dag_impl, proof_expr = parse_bit_cert(
                    item["cert_disp"], ref, bit, spec_ref=spec_sym, builder=builder,
                )
                builder.decls.append(f"p{cid} : BitExpr := {dag_impl}")
                builder.decls.append(
                    f"cert{cid} : Square({spec_sym}, p{cid}) := {{d}} => "
                    f"bit_sim_square(d, {spec_sym}, p{cid}, {{rho}} => {proof_expr})"
                )
                cert_tests.append(f"test p{cid} = {impl_src}")
                tests += 1
            else:
                parse_bit_cert(item["cert_disp"], ref, bit)
            cid = seen_certs[dedup_key]
            cert_tests.append(f"test cert{cid}(1, env1) = qed")
            tests += 1
    for arm in ARMS:
        require(count(report, arm + "_cands") == sum(r[arm]["candidates_tested"] for r in rows)
                and count(report, arm + "_example_passed") == sum(r[arm]["example_passed"] for r in rows),
                "wrong synthesis totals")
    base_mods = [
        "surface.disp", "wire/word_laws.disp", "wire/bit_expr.disp",
        "wire/bit_cong.disp", "wire/bit_specs.disp", "wire/graph.disp",
    ]
    if builder.needs_bit_cert:
        base_mods[3:3] = ["wire/bit_proof.disp"]
        base_mods.insert(5, "wire/bit_cert.disp")
    mod_lines = imports(*base_mods)
    mod_lines.append(
        "let Square := {a, b} => {d : Nat} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, "
        "Nat -> Word(d), Word(d), {rho} => bit_eval(d, rho, a), {rho} => rho, "
        "{code, rho} => bit_eval(d, rho, code), {_rho, v} => v, b)"
    )
    mod_lines.extend(builder.decls)
    test_lines = imports(*base_mods)
    test_lines.append("let env1 := {i} => (is_zero(i), i == 1)")
    test_lines.extend(cert_tests)
    return mod_lines, test_lines, tests, len(seen_certs)


def certify_generation(report, gen, archive, session):
    mod_lines, test_lines, tests, unique_certs = bit_cert_tests(report, gen, archive)
    cert_res = session.verify(f"bitcert{gen}", test_lines, tests, module_lines=mod_lines)
    cert_res["unique_certs"] = unique_certs
    report["disp_certification"] = cert_res
    next_archive = list(archive)
    for arm in ARMS:
        certified = 0
        for row in report["results"]:
            item = row[arm]
            item["kernel_certified"] = item["proof_produced"]
            if item["kernel_certified"]:
                certified += 1
                if arm == "warm":
                    next_archive.append(expression(item["bit_expr_disp"], "BitExpr", 1))
        report[arm + "_kernel_certified"] = certified
    report["lib_after"] = len(next_archive)
    return next_archive


def run_track_b(args, session):
    archive, history = [], []
    for gen in range(1, 5):
        report = benchmark(args, args.synth_host, "wire-track-b", f"--gen={gen}", archive=archive)
        archive = certify_generation(report, gen, archive, session)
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


def parse_verify_result(line, expected_ord, path, expected):
    require(isinstance(line, str) and line.endswith("\n"), "truncated verification result")
    parts = line.rstrip("\n").split(" ", 5)
    require(len(parts) == 6 and parts[0] == "RESULT", f"malformed verification result: {line!r}")
    require(parts[1] == str(expected_ord), f"ordinal mismatch: expected {expected_ord}, got {parts[1]!r}")
    require(parts[2] == "PASS", f"verification failed: {line.strip()}")
    require(expected > 0 and parts[3] == str(expected) and parts[4] == "0",
            f"test count mismatch: expected {expected}/0, got {parts[3]}/{parts[4]}")
    require(parts[5] == str(path), f"path mismatch: expected {path}, got {parts[5]!r}")


class VerifySession:
    """One persistent capped `disp test --verify --stdin --profile` process for sequential requests."""

    def __init__(self, disp=DISP, request_timeout_s=600, session_timeout_s=2400, proof_policy=None):
        self.disp = Path(disp)
        self.request_timeout_s = request_timeout_s
        self.session_timeout_s = session_timeout_s
        self.proof_policy = proof_policy
        self.tmp = None
        self.proc = None
        self.stdout_q = None
        self.stderr_lines = None
        self.threads = []
        self.ord = 0

    def __enter__(self):
        require(self.disp.is_file(), f"missing Disp executable {self.disp}")
        self.tmp = tempfile.TemporaryDirectory(prefix="wire-session-")
        self.stdout_q = queue.Queue()
        self.stderr_lines = []
        cmd = [
            "env", "DISP_MEM_MAX=6G", "DISP_SWAP_MAX=512M", f"DISP_TIMEOUT={self.session_timeout_s}",
            str(ROOT / "scripts/capped.sh"),
            str(self.disp), "test", "--verify", "--stdin", "--profile",
        ]
        if self.proof_policy:
            cmd.append(f"--proof-policy={self.proof_policy}")
        self.proc = subprocess.Popen(
            cmd, cwd=ROOT, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, env=dict(os.environ, DISP_ROOT=str(ROOT)),
        )

        def read_stdout():
            assert self.proc is not None and self.proc.stdout is not None
            for line in self.proc.stdout:
                self.stdout_q.put(line)
            self.stdout_q.put(None)

        def read_stderr():
            assert self.proc is not None and self.proc.stderr is not None
            for line in self.proc.stderr:
                self.stderr_lines.append(line)

        for target in (read_stdout, read_stderr):
            t = threading.Thread(target=target, daemon=True)
            t.start()
            self.threads.append(t)
        return self

    def verify(self, name, lines, expected, module_lines=None):
        require(self.proc is not None and self.tmp is not None and self.stdout_q is not None,
                "VerifySession is not active")
        require(expected > 0, f"expected positive test count for {name}")
        self.ord += 1
        final_lines = list(lines)
        if module_lines is not None:
            mod_path = Path(self.tmp.name) / f"{self.ord:02d}_{name}_receipts.disp"
            mod_path.write_text("\n".join(module_lines) + "\n")
            insert_at = 0
            while insert_at < len(final_lines) and final_lines[insert_at].startswith("open use "):
                insert_at += 1
            final_lines.insert(insert_at, f'open use "{mod_path}"')
        path = Path(self.tmp.name) / f"{self.ord:02d}_{name}.test.disp"
        path.write_text("\n".join(final_lines) + "\n")
        err_before = len(self.stderr_lines)
        start = perf_counter_ns()
        assert self.proc.stdin is not None
        try:
            self.proc.stdin.write(f"{path}\n")
            self.proc.stdin.flush()
        except OSError as error:
            raise RuntimeError(f"verification session pipe failed on {name}: {error}\n{''.join(self.stderr_lines[err_before:])}") from error
        try:
            line = self.stdout_q.get(timeout=self.request_timeout_s)
        except queue.Empty as error:
            self._kill()
            raise RuntimeError(
                f"verification timed out after {self.request_timeout_s}s on {name}\n{''.join(self.stderr_lines[err_before:])}"
            ) from error
        if line is None:
            raise RuntimeError(f"verification session exited early on {name}\n{''.join(self.stderr_lines[err_before:])}")
        try:
            parse_verify_result(line, self.ord, path, expected)
            require(self.stdout_q.empty(), "unexpected extra stdout lines from verification session")
        except RuntimeError as error:
            self._kill()
            raise RuntimeError(f"{error}\n{''.join(self.stderr_lines[err_before:])}") from error
        max_test_ms = 0.0
        verify_search_ms = 0.0
        verify_check_ms = 0.0
        verify_extra_ms = 0.0
        verify_decls = 0
        slowest_decl = None
        path_str = str(path)
        deadline = perf_counter_ns() + 1_000_000_000
        while perf_counter_ns() < deadline:
            seen_tests = sum(
                1 for ln in list(self.stderr_lines[err_before:])
                if ln.startswith("test_ns ") and len(ln[8:].rsplit(" ", 3)) == 4 and ln[8:].rsplit(" ", 3)[0] == path_str
            )
            if seen_tests >= expected:
                break
            sleep(0.005)
        for err_line in list(self.stderr_lines[err_before:]):
            if err_line.startswith("test_ns "):
                parts = err_line[8:].rsplit(" ", 3)
                if len(parts) == 4 and parts[0] == path_str:
                    max_test_ms = max(max_test_ms, (int(parts[3]) - int(parts[2])) / 1e6)
            elif err_line.startswith("verify_ns "):
                parts = err_line[10:].strip().rsplit(" ", 8)
                if len(parts) == 9:
                    vpath, decl, t0, t_search, t_init, t_done, n_deps, used_extra, stage = parts
                    s_ms = (int(t_search) - int(t0)) / 1e6
                    i_ms = (int(t_init) - int(t_search)) / 1e6
                    e_ms = (int(t_done) - int(t_init)) / 1e6
                    tot_ms = (int(t_done) - int(t0)) / 1e6
                    verify_search_ms += s_ms
                    verify_check_ms += i_ms
                    verify_extra_ms += e_ms
                    verify_decls += 1
                    if slowest_decl is None or tot_ms > slowest_decl["total_ms"]:
                        slowest_decl = {
                            "decl": f"{Path(vpath).name}:{decl}",
                            "total_ms": round(tot_ms, 2),
                            "search_ms": round(s_ms, 2),
                            "check_ms": round(i_ms, 2),
                            "extra_ms": round(e_ms, 2),
                            "deps": int(n_deps),
                            "stage": stage,
                        }
        return {
            "tests_passed": expected,
            "wall_ns": perf_counter_ns() - start,
            "max_test_ms": round(max_test_ms, 3),
            "verify_decls": verify_decls,
            "verify_search_ms": round(verify_search_ms, 2),
            "verify_check_ms": round(verify_check_ms, 2),
            "verify_extra_ms": round(verify_extra_ms, 2),
            "slowest_decl": slowest_decl,
        }

    def _kill(self):
        if self.proc is not None and self.proc.poll() is None:
            self.proc.kill()
            try:
                self.proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                pass

    def __exit__(self, exc_type, exc, tb):
        try:
            if self.proc is not None:
                if exc_type is None:
                    if self.proc.poll() is None:
                        try:
                            assert self.proc.stdin is not None
                            self.proc.stdin.write("\n")
                            self.proc.stdin.flush()
                            self.proc.stdin.close()
                        except OSError:
                            pass
                    rc = self.proc.wait(timeout=30)
                    for t in self.threads:
                        t.join(timeout=5)
                    trailing = []
                    while self.stdout_q is not None:
                        try:
                            item = self.stdout_q.get_nowait()
                        except queue.Empty:
                            break
                        if item is not None:
                            trailing.append(item)
                    require(not trailing, f"unexpected trailing verification output: {trailing!r}")
                    require(rc == 0, f"verification session exited with {rc}\n{''.join(self.stderr_lines)}")
                else:
                    self._kill()
        finally:
            if self.tmp is not None:
                self.tmp.cleanup()
                self.tmp = None


def verify(name, lines, expected, proof_policy=None):
    with VerifySession(proof_policy=proof_policy) as session:
        return session.verify(name, lines, expected)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--evolve-host")
    parser.add_argument("--synth-host")
    parser.add_argument("--remote-cmd", default="ssh", help="command accepting HOST COMMAND")
    parser.add_argument("--remote-dir", help="remote repository path, defaults to the login directory")
    parser.add_argument("--threads", type=int, help="workers per benchmark (default automatic)")
    parser.add_argument("--proof-policy", help="optional Disp proof-discovery policy passed to --stdin verifier")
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
    certs = certificate_tests(synth)
    with VerifySession(proof_policy=args.proof_policy) as session:
        study["track_b_certified_archive_synth"] = run_track_b(args, session)
        replay_status = session.verify("replay", *replay) if replay[1] else {"tests_passed": 0, "wall_ns": 0}
        cert_status = session.verify("certificates", *certs)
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
