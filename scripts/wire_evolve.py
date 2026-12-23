#!/usr/bin/env python
"""Run the wire studies and check their receipts locally with the Disp kernel."""

import argparse
import ast
from concurrent.futures import ThreadPoolExecutor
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


def run(command, seconds=600):
    try:
        result = subprocess.run(command, cwd=ROOT, text=True, capture_output=True, timeout=seconds)
    except (OSError, subprocess.TimeoutExpired) as error:
        raise RuntimeError(f"could not run {command[0]}: {error}") from error
    require(result.returncode == 0,
            f"{shlex.join(command)} failed ({result.returncode})\n{result.stdout}\n{result.stderr}")
    return result.stdout


def run_local(command, seconds=600):
    env = ["env", "DISP_MEM_MAX=4G", "DISP_SWAP_MAX=256M", f"DISP_TIMEOUT={seconds}"]
    return run([*env, str(ROOT / "scripts/capped.sh"), *command], seconds + 30)


def benchmark(args, host, *flags):
    command = [
        "cargo", "run", "--quiet", "--locked", "--release",
        "--manifest-path", "boot/disp-boot/Cargo.toml", "--bin", "disp-boot", "--", *flags,
    ]
    if args.threads:
        command.append(f"--threads={args.threads}")
    if host:
        require(not host.startswith("-"), "invalid remote host")
        remote = 'export PATH="$HOME/.cargo/bin:$PATH" && ' + shlex.join(command)
        if args.remote_dir:
            remote = f"cd {shlex.quote(args.remote_dir)} && {remote}"
        output = run([*shlex.split(args.remote_cmd), host, remote])
    else:
        output = run_local(command)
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


def expression(source, family, arity):
    """Rebuild only constructor trees, never splice untrusted source into a test."""
    require(isinstance(source, str) and len(source) <= 8192, "invalid expression")
    if family == "WExpr":
        constants, variable, unary, binary = {"WZero"}, "WVar", set(), {"WAdd"}
    else:
        constants, variable = {"BZero", "BOne"}, "BVar"
        unary = {"BNot", "BNeg", "BShl1", "BShr1"}
        binary = {"BAdd", "BSub", "BXor", "BAnd", "BOr"}

    def emit(node):
        call = isinstance(node, ast.Call)
        attr = node.func if call else node
        require(isinstance(attr, ast.Attribute) and isinstance(attr.value, ast.Name)
                and attr.value.id == family, "invalid constructor")
        tag = attr.attr
        if not call:
            require(tag in constants, "invalid constant")
            return f"{family}.{tag}"
        require(not node.keywords, "invalid keyword argument")
        if tag == variable:
            require(len(node.args) == 1 and isinstance(node.args[0], ast.Constant), "invalid variable")
            index = node.args[0].value
            require(type(index) is int and 0 <= index < arity, "variable out of range")
            return f"{family}.{tag}({index})"
        require((tag in unary and len(node.args) == 1) or (tag in binary and len(node.args) == 2),
                "invalid operator or arity")
        return f"{family}.{tag}({', '.join(map(emit, node.args))})"

    try:
        return emit(ast.parse(source, mode="eval").body)
    except (SyntaxError, ValueError, RecursionError) as error:
        raise RuntimeError("malformed constructor tree") from error


def list_pattern(item):
    return rf"\[(?:{item}(?:, {item})*)?\]"


PATH = list_pattern(r"WDir\.(?:Left|Right)")
TRACE = re.compile(list_pattern(rf"WStep\.new\({PATH}, WRule\.(?:AssocR|AssocL|Comm|ZeroR|ZeroL)\)"))


def wexpr_metrics(source):
    """Return (nodes, span, target_cost) for a validated WExpr constructor tree."""
    def walk(node):
        if isinstance(node, ast.Attribute):
            return (1, 0)
        tag = node.func.attr
        if tag == "WVar":
            return (1, 0)
        ln, ls = walk(node.args[0])
        rn, rs = walk(node.args[1])
        return (1 + ln + rn, 1 + max(ls, rs))

    nodes, span = walk(ast.parse(source, mode="eval").body)
    return nodes, span, nodes + 4 * span


def expected_study_heldout():
    """Independently regenerate the exact alpha-unique study held-out cohorts (4 gens, 16 train / 24 held-out)."""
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
    heldout_by_gen = {}
    for g in range(1, 5):
        shifted = g == 4
        gen(2 * g, 16, shifted, used)
        heldout_by_gen[g] = gen(2 * g + 1, 24, shifted, used)
    return heldout_by_gen


def replay_tests(study):
    lines = imports("surface.disp", "raw option.disp", "wire/word_laws.disp", "wire/search.disp")
    lines.append("let env := {i} => (is_zero(i), i == 1)")
    track = study.get("track_a_cold_policy", {})
    require(isinstance(track, dict), "missing policy report")
    history = track.get("history", [])
    require(isinstance(history, list) and len(history) == track.get("generations") == 4,
            "incomplete study history")
    require(track.get("heldout_count") == 24, "unexpected held-out cohort size")
    expected_cohorts = expected_study_heldout()
    horizon_h = track.get("horizon_h")
    require(type(horizon_h) is int and horizon_h > 0, "invalid horizon_h")
    tasks, inputs = set(), set()
    promotions = 0
    for gen, row in enumerate(history, 1):
        require(isinstance(row, dict) and row.get("gen") == gen
                and type(row.get("promoted")) is bool, "invalid generation")
        expected_pairs = expected_cohorts[gen]
        expected_init_total = sum(wexpr_metrics(expr)[2] for _, expr in expected_pairs)
        require(all(type(row.get(k)) is int and row.get(k) > 0 for k in ("inc_cost", "cand_cost")),
                f"gen {gen}: missing or non-positive aggregate cost")
        for side, cost_key in (("inc", "inc_cost"), ("cand", "cand_cost")):
            m = row.get(side)
            require(isinstance(m, dict), f"gen {gen}: missing {side} metrics")
            for k in ("total_initial_cost", "total_best_cost", "total_expansions",
                      "total_moves", "ready_work", "proxy_lifetime", "wall_ns"):
                require(type(m.get(k)) is int and m.get(k) >= 0, f"gen {gen}: invalid {side}.{k}")
            require(m["total_initial_cost"] == expected_init_total,
                    f"gen {gen}: {side}.total_initial_cost mismatch")
            require(m["total_best_cost"] == row[cost_key] and m["total_best_cost"] > 0,
                    f"gen {gen}: {side}.total_best_cost mismatch")
            require(m["ready_work"] == m["total_moves"] + m["total_expansions"],
                    f"gen {gen}: {side}.ready_work mismatch")
            require(m["proxy_lifetime"] == m["ready_work"] + horizon_h * m["total_best_cost"],
                    f"gen {gen}: {side}.proxy_lifetime mismatch")
        deliveries = row.get("promoted_deliveries")
        expected = track["heldout_count"] if row["promoted"] else 0
        require(isinstance(deliveries, list) and len(deliveries) == expected, "missing or extra deliveries")
        promotions += row["promoted"]
        gen_best_total = 0
        for idx_in_gen, item in enumerate(deliveries):
            require(isinstance(item, dict), "invalid delivery")
            task = item.get("task")
            require(isinstance(task, str) and task and task not in tasks, "missing or duplicate task")
            require(all(type(item.get(k)) is int and item.get(k) > 0 for k in ("initial_cost", "best_cost")),
                    "missing or non-positive costs")
            initial = expression(item.get("initial_disp"), "WExpr", 12)
            best = expression(item.get("best_disp"), "WExpr", 12)
            exp_task, exp_initial = expected_pairs[idx_in_gen]
            require(task == exp_task and initial == exp_initial,
                    f"delivery mismatch at gen {gen}[{idx_in_gen}]: expected {exp_task}")
            _, _, rec_init = wexpr_metrics(initial)
            _, _, rec_best = wexpr_metrics(best)
            require(item["initial_cost"] == rec_init and item["best_cost"] == rec_best,
                    f"recomputed cost mismatch on {task}")
            gen_best_total += rec_best
            trace = item.get("trace_disp")
            require(isinstance(trace, str) and len(trace) <= 16384 and TRACE.fullmatch(trace),
                    "malformed trace")
            require(initial not in inputs, "duplicate workload")
            tasks.add(task)
            inputs.add(initial)
            i = len(tasks)
            lines.extend([
                f"let a{i} := {initial}",
                f"let b{i} := {best}",
                f"let t{i} := {trace}",
                f"test wtrace_apply(a{i}, t{i}) = Some(b{i})",
                f"test wtrace_sim_square(1, a{i}, t{i}, b{i}, qed, env) = qed",
            ])
        if row["promoted"]:
            require(gen_best_total == row["cand_cost"] == row["cand"]["total_best_cost"],
                    f"gen {gen} cand_cost aggregate mismatch: {gen_best_total} != {row.get('cand_cost')}")
    require(promotions == track.get("promotions") and promotions > 0, "missing promotions")
    return lines, 2 * len(tasks)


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
    certs = certificate_tests(synth)
    replay_status = verify("replay", *replay)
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
