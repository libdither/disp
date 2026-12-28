#!/usr/bin/env python
"""Phase 2/5 x86-64 hardware benchmark & lifetime break-even check.

Emits both handwritten x86-64 control loops and automatically lowered counted loops
(`lower_unary_loop_x86` from certified `BitExpr` definitions in `lib/wire/synth_cert.disp`)
through Disp's own `lib/x86/emit.disp`, checks instruction encoding with `x86_verify_encoded`,
and runs paired AB/BA hardware cycle measurements via `disp-boot bench-x86`.
"""

from fractions import Fraction
import json
import os
from pathlib import Path
from statistics import median, quantiles
import subprocess
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[2]
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")
BOOT = ROOT / "boot/disp-boot/target/release/disp-boot"
if not BOOT.exists() and "CARGO_TARGET_DIR" in os.environ:
    BOOT = Path(os.environ["CARGO_TARGET_DIR"]) / "release/disp-boot"

PREAMBLE = r'''
open use "lib/surface.disp"
open use raw "lib/raw_util.disp"
open use raw "lib/io.disp"
open use raw "lib/wasm/u64.disp"
open use raw "lib/x86/isa.disp"
open use raw "lib/x86/emit.disp"
open use raw "lib/x86/verify.disp"
open use raw "lib/legacy_compiler/flywheel/elf_audit.disp"

let emit := {code} => {
	let bytes := x86_emit(code)
	if (x86_verify_encoded(code, bytes)) { image_hex(bytes) } else { "" }
}
'''

AUTO_PREAMBLE = r'''
open use "lib/surface.disp"
open use "lib/option.disp"
open use "lib/wire/synth_cert.disp"
open use raw "lib/raw_util.disp"
open use raw "lib/io.disp"
open use raw "lib/x86/emit.disp"
open use raw "lib/x86/verify.disp"
open use raw "lib/legacy_compiler/flywheel/elf_audit.disp"

let emit_opt := {opt} =>
	if let Some(code) = opt {
		let bytes := x86_emit(code)
		if (x86_verify_encoded(code, bytes)) { image_hex(bytes) } else { "" }
	} else { "" }
'''

PROGRAMS = {
    "triple_imul": r'''[
	XInstr.MovReg(Reg.RAX, Reg.RDI),
	XInstr.MovImm(Reg.R10, U64.of_nat(3)),
	XInstr.MovReg(Reg.RCX, Reg.RSI),
	XInstr.CmpImm32(Reg.RCX, 0),
	XInstr.Jcc(Cond.E, 9),
	XInstr.IMul(Reg.RAX, Reg.R10),
	XInstr.AddImm32(Reg.RAX, 1),
	XInstr.SubImm32(Reg.RCX, 1),
	XInstr.Jmp(3),
	XInstr.ShlImm(Reg.RAX, 32),
	XInstr.ShrImm(Reg.RAX, 32),
	XInstr.Ret,
]''',
    "triple_lea": r'''[
	XInstr.MovReg(Reg.RAX, Reg.RDI),
	XInstr.MovReg(Reg.RCX, Reg.RSI),
	XInstr.CmpImm32(Reg.RCX, 0),
	XInstr.Jcc(Cond.E, 7),
	XInstr.Lea(Reg.RAX, Reg.RAX, Reg.RAX, 2, 1),
	XInstr.SubImm32(Reg.RCX, 1),
	XInstr.Jmp(2),
	XInstr.ShlImm(Reg.RAX, 32),
	XInstr.ShrImm(Reg.RAX, 32),
	XInstr.Ret,
]''',
    "five_imul": r'''[
	XInstr.MovReg(Reg.RAX, Reg.RDI),
	XInstr.MovImm(Reg.R10, U64.of_nat(5)),
	XInstr.MovReg(Reg.RCX, Reg.RSI),
	XInstr.CmpImm32(Reg.RCX, 0),
	XInstr.Jcc(Cond.E, 9),
	XInstr.IMul(Reg.RAX, Reg.R10),
	XInstr.AddImm32(Reg.RAX, 1),
	XInstr.SubImm32(Reg.RCX, 1),
	XInstr.Jmp(3),
	XInstr.ShlImm(Reg.RAX, 32),
	XInstr.ShrImm(Reg.RAX, 32),
	XInstr.Ret,
]''',
    "five_lea": r'''[
	XInstr.MovReg(Reg.RAX, Reg.RDI),
	XInstr.MovReg(Reg.RCX, Reg.RSI),
	XInstr.CmpImm32(Reg.RCX, 0),
	XInstr.Jcc(Cond.E, 7),
	XInstr.Lea(Reg.RAX, Reg.RAX, Reg.RAX, 4, 1),
	XInstr.SubImm32(Reg.RCX, 1),
	XInstr.Jmp(2),
	XInstr.ShlImm(Reg.RAX, 32),
	XInstr.ShrImm(Reg.RAX, 32),
	XInstr.Ret,
]''',
    "arr_scalar": r'''[
	XInstr.MovImm(Reg.RAX, U64.zero),
	XInstr.MovImm(Reg.RCX, U64.zero),
	XInstr.Cmp(Reg.RCX, Reg.R9),
	XInstr.Jcc(Cond.AE, 8),
	XInstr.LoadIdx(Reg.R10, Reg.R8, Reg.RCX, 8, 0),
	XInstr.Add(Reg.RAX, Reg.R10),
	XInstr.AddImm32(Reg.RCX, 1),
	XInstr.Jmp(2),
	XInstr.ShlImm(Reg.RAX, 32),
	XInstr.ShrImm(Reg.RAX, 32),
	XInstr.Ret,
]''',
    "arr_unroll4": r'''[
	XInstr.MovImm(Reg.RAX, U64.zero),
	XInstr.MovImm(Reg.RCX, U64.zero),
	XInstr.MovReg(Reg.R11, Reg.R9),
	XInstr.Sub(Reg.R11, Reg.RCX),
	XInstr.CmpImm32(Reg.R11, 4),
	XInstr.Jcc(Cond.B, 16),
	XInstr.LoadIdx(Reg.R10, Reg.R8, Reg.RCX, 8, 0),
	XInstr.LoadIdx(Reg.R11, Reg.R8, Reg.RCX, 8, 8),
	XInstr.Add(Reg.R10, Reg.R11),
	XInstr.LoadIdx(Reg.RDI, Reg.R8, Reg.RCX, 8, 16),
	XInstr.LoadIdx(Reg.RSI, Reg.R8, Reg.RCX, 8, 24),
	XInstr.Add(Reg.RDI, Reg.RSI),
	XInstr.Add(Reg.R10, Reg.RDI),
	XInstr.Add(Reg.RAX, Reg.R10),
	XInstr.AddImm32(Reg.RCX, 4),
	XInstr.Jmp(2),
	XInstr.Cmp(Reg.RCX, Reg.R9),
	XInstr.Jcc(Cond.AE, 22),
	XInstr.LoadIdx(Reg.R10, Reg.R8, Reg.RCX, 8, 0),
	XInstr.Add(Reg.RAX, Reg.R10),
	XInstr.AddImm32(Reg.RCX, 1),
	XInstr.Jmp(16),
	XInstr.ShlImm(Reg.RAX, 32),
	XInstr.ShrImm(Reg.RAX, 32),
	XInstr.Ret,
]''',
    "auto_triple_loop": r'''lower_unary_loop_x86(BitExpr.BAdd(BitExpr.BVar(0), BitExpr.BShl1(BitExpr.BVar(0))), true)''',
    "auto_five_loop": r'''lower_unary_loop_x86(BitExpr.BAdd(BitExpr.BVar(0), BitExpr.BShl1(BitExpr.BShl1(BitExpr.BVar(0)))), true)''',
    "auto_nine_lea_loop": r'''{
	let x := BitExpr.BVar(0)
	lower_unary_loop_x86(BitExpr.BAdd(x, BitExpr.BShl1(BitExpr.BShl1(BitExpr.BShl1(x)))), true)
}''',
    "auto_nine_spec_loop": r'''{
	let x := BitExpr.BVar(0)
	let x2 := BitExpr.BAdd(x, x)
	let x3 := BitExpr.BAdd(x2, x)
	let x4 := BitExpr.BAdd(x3, x)
	let x5 := BitExpr.BAdd(x4, x)
	let x6 := BitExpr.BAdd(x5, x)
	let x7 := BitExpr.BAdd(x6, x)
	let x8 := BitExpr.BAdd(x7, x)
	lower_unary_loop_x86(BitExpr.BAdd(x8, x), true)
}''',
    "auto_nine_comp_lea_loop": r'''{
	let x := BitExpr.BVar(0)
	let x3 := BitExpr.BAdd(x, BitExpr.BShl1(x))
	lower_unary_loop_x86(BitExpr.BAdd(x3, BitExpr.BShl1(x3)), true)
}''',
}

AUTO_PROGRAMS = {name for name in PROGRAMS if name.startswith("auto_")}


def counter_hz(cpu: int, kind: str) -> Fraction:
    if "COUNTER_HZ" in os.environ:
        return Fraction(os.environ["COUNTER_HZ"])
    base = Path(f"/sys/devices/system/cpu/cpu{cpu}")
    path = base / ("cpufreq/scaling_cur_freq" if kind == "rdpru_aperf" else "tsc_freq_khz")
    if not path.exists():
        raise SystemExit(f"Set COUNTER_HZ to calibrate {kind} on this host")
    return Fraction(int(path.read_text().strip()) * 1000)


def strict_crossover(setup_ns: int, saving_ns: Fraction) -> int | None:
    if saving_ns <= 0:
        return None
    ratio = Fraction(setup_ns) / saving_ns
    return ratio.numerator // ratio.denominator + 1


def run_disp_emit(prog: str, label: str, timeout_s: int = 240) -> tuple[dict[str, str], int]:
    t0 = perf_counter_ns()
    r = subprocess.run(
        [
            "systemd-run", "--user", "--scope", "-q",
            "-p", "MemoryMax=3G", "-p", "MemorySwapMax=256M",
            "timeout", f"{timeout_s}s", str(DISP), "run", "-e", prog,
        ],
        cwd=ROOT,
        env=dict(os.environ, DISP_ROOT=str(ROOT)),
        text=True,
        capture_output=True,
    )
    elapsed = perf_counter_ns() - t0
    if r.returncode != 0:
        raise RuntimeError(f"x86 emit failed for {label}:\n{r.stdout}\n{r.stderr}")
    return dict(line.split("=", 1) for line in r.stdout.splitlines() if "=" in line), elapsed


def emit_handwritten_pair(name_a: str, name_b: str) -> tuple[str, str, int]:
    prog = (
        PREAMBLE
        + f'let code_a := {PROGRAMS[name_a]}\n'
        + f'let code_b := {PROGRAMS[name_b]}\n'
        + 'let eff_bind := IO.bind\n'
        + 'main := {\n'
        + '  _ <- IO.print(raw_str_concat(["a=", emit(code_a)]))\n'
        + '  IO.print(raw_str_concat(["b=", emit(code_b)]))\n'
        + '}\n'
    )
    out, elapsed = run_disp_emit(prog, f"{name_a}/{name_b}", timeout_s=120)
    if not out.get("a") or not out.get("b"):
        raise RuntimeError(f"x86_verify_encoded rejected {name_a} or {name_b}")
    return out["a"], out["b"], elapsed


def emit_all_auto() -> tuple[dict[str, str], int]:
    names = sorted(AUTO_PROGRAMS)
    defs = "".join(f"let p_{n} := {PROGRAMS[n]}\n" for n in names)
    prints = "".join(f'  _ <- IO.print(raw_str_concat(["{n}=", emit_opt(p_{n})]))\n' for n in names[:-1])
    last = names[-1]
    prog = (
        AUTO_PREAMBLE + defs
        + 'let eff_bind := IO.bind\nmain := {\n'
        + prints
        + f'  IO.print(raw_str_concat(["{last}=", emit_opt(p_{last})]))\n'
        + '}\n'
    )
    out, elapsed = run_disp_emit(prog, "automated lower_unary_loop_x86 batch", timeout_s=240)
    for n in names:
        if not out.get(n):
            raise RuntimeError(f"x86_verify_encoded or lower_unary_loop_x86 rejected {n}")
    return out, elapsed


def bench(a_hex: str, b_hex: str, args: list[int], mem: list[int] | None = None, reps: int = 256, pairs: int = 24) -> tuple[dict, int]:
    cmd = [
        str(BOOT), "bench-x86",
        f"--a={a_hex}", f"--b={b_hex}",
        f"--args={','.join(str(x) for x in args)}",
        f"--reps={reps}", f"--pairs={pairs}", "--samples=5",
    ]
    if mem is not None:
        cmd.append(f"--mem={','.join(str(x) for x in mem)}")
    t0 = perf_counter_ns()
    r = subprocess.run(cmd, cwd=ROOT, text=True, capture_output=True, timeout=60)
    elapsed = perf_counter_ns() - t0
    if r.returncode != 0:
        raise RuntimeError(f"bench-x86 failed:\n{r.stdout}\n{r.stderr}")
    return json.loads(r.stdout), elapsed


def summarize(
    label: str,
    kind: str,
    emit_scope: str,
    a_hex: str,
    b_hex: str,
    rep: dict,
    emit_ns: int,
    bench_ns: int,
    cpu: int,
    control_emit_ns: int = 0,
) -> dict:
    pairs_data = rep["pairs"]
    expected_orders = ["AB", "BA"] * (len(pairs_data) // 2)
    if [p["order"] for p in pairs_data] != expected_orders:
        raise RuntimeError(f"unexpected AB/BA order in {label}")
    a_cyc = median(p["a"]["median_cycles"] for p in pairs_data)
    b_cyc = median(p["b"]["median_cycles"] for p in pairs_data)
    noise = median(max(p["a"]["iqr_cycles"], p["b"]["iqr_cycles"]) for p in pairs_data)
    deltas = [p["delta_cycles"] for p in pairs_data]
    ab_deltas = [p["delta_cycles"] for p in pairs_data if p["order"] == "AB"]
    ba_deltas = [p["delta_cycles"] for p in pairs_data if p["order"] == "BA"]
    q1, med_delta, q3 = quantiles(deltas, n=4)
    wins = sum(1 for d in deltas if d > 0)
    # Require positive lower quartile AND both AB and BA order medians above noise.
    reliable = q1 > noise and median(ab_deltas) > noise and median(ba_deltas) > noise
    hz = counter_hz(cpu, rep["counter_kind"])
    freq_ghz = float(hz) / 1e9
    saving_ns = Fraction(str(med_delta)) * Fraction(10**9) / hz
    readiness_ns = emit_ns + control_emit_ns + bench_ns
    crossover = strict_crossover(readiness_ns, saving_ns) if reliable else None
    out = {
        "benchmark": label,
        "kind": kind,
        "emit_scope": emit_scope,
        "bytes_a": len(a_hex) // 2,
        "bytes_b": len(b_hex) // 2,
        "return_value": rep["value"],
        "counter": rep["counter_kind"],
        "estimated_ghz": round(freq_ghz, 3),
        "freq_note": "sampled_cpufreq_estimate",
        "cpu": rep["cpu_id"],
        "pairs": len(deltas),
        "b_wins": wins,
        "reliable": reliable,
        "a_median_cycles": round(a_cyc, 2),
        "b_median_cycles": round(b_cyc, 2),
        "median_saving_cycles": round(med_delta, 2),
        "ab_median_saving_cycles": round(median(ab_deltas), 2),
        "ba_median_saving_cycles": round(median(ba_deltas), 2),
        "quartiles_saving_cycles": [round(q1, 2), round(med_delta, 2), round(q3, 2)],
        "median_iqr_cycles": round(noise, 2),
        "speedup_x": round(a_cyc / b_cyc, 3) if b_cyc > 0 else 1.0,
        "bench_ms": round(bench_ns / 1e6, 2),
        "strict_breakeven_calls_readiness_plus_bench": crossover,
        "raw_deltas_cycles": deltas,
    }
    if emit_scope == "per_pair":
        out["incremental_emit_ms"] = round(emit_ns / 1e6, 2)
    else:
        out["standalone_readiness_ms"] = round(readiness_ns / 1e6, 2)
        out["shared_auto_verify_and_emit_batch_ms"] = round(emit_ns / 1e6, 2)
        if control_emit_ns:
            out["control_pair_emit_ms"] = round(control_emit_ns / 1e6, 2)
        if kind == "automated_vs_handwritten_control":
            out["control_loop_note"] = "handwritten_control_uses_different_loop_branch_structure"
    return out


def main() -> None:
    cpu = min(os.sched_getaffinity(0))
    os.sched_setaffinity(0, {cpu})

    arr259 = [(i * 2654435761 + 0x7FFF0001) & 0xFFFFFFFF for i in range(259)]
    x_ref = 7
    for _ in range(256):
        x_ref = (x_ref * 3 + 1) & 0xFFFFFFFF
    y_ref = 7
    for _ in range(256):
        y_ref = (y_ref * 5 + 1) & 0xFFFFFFFF
    z_ref = 7
    for _ in range(256):
        z_ref = (z_ref * 9 + 1) & 0xFFFFFFFF
    arr_ref = sum(arr259) & 0xFFFFFFFF

    specs = [
        ("cegis_triple_imul_vs_lea_256", "handwritten_control_loop_encoded_via_disp", "triple_imul", "triple_lea", [7, 256, 0, 0], None, x_ref),
        ("cegis_five_imul_vs_lea_256", "handwritten_control_loop_encoded_via_disp", "five_imul", "five_lea", [7, 256, 0, 0], None, y_ref),
        ("phase2_array259_scalar_vs_unroll4_bal", "handwritten_control_loop_encoded_via_disp", "arr_scalar", "arr_unroll4", [0, 0, 0, 0], arr259, arr_ref),
        ("auto_triple_imul_vs_lower_unary_loop_256", "automated_lower_unary_loop_x86_vs_imul_control", "triple_imul", "auto_triple_loop", [7, 256, 0, 0], None, x_ref),
        ("auto_five_imul_vs_lower_unary_loop_256", "automated_lower_unary_loop_x86_vs_imul_control", "five_imul", "auto_five_loop", [7, 256, 0, 0], None, y_ref),
        ("auto_triple_lea_vs_lower_unary_loop_256", "automated_lower_unary_loop_x86_vs_lea_control", "triple_lea", "auto_triple_loop", [7, 256, 0, 0], None, x_ref),
        ("auto_five_lea_vs_lower_unary_loop_256", "automated_lower_unary_loop_x86_vs_lea_control", "five_lea", "auto_five_loop", [7, 256, 0, 0], None, y_ref),
        ("auto_nine_spec_vs_lea_lower_unary_loop_256", "automated_lower_unary_loop_x86_both_sides", "auto_nine_spec_loop", "auto_nine_lea_loop", [7, 256, 0, 0], None, z_ref),
        ("auto_nine_comp_lea_vs_lea_lower_unary_loop_256", "automated_lower_unary_loop_x86_both_sides", "auto_nine_comp_lea_loop", "auto_nine_lea_loop", [7, 256, 0, 0], None, z_ref),
        ("auto_nine_spec_vs_comp_lea_lower_unary_loop_256", "automated_lower_unary_loop_x86_both_sides", "auto_nine_spec_loop", "auto_nine_comp_lea_loop", [7, 256, 0, 0], None, z_ref),
    ]

    handwritten_cache: dict[str, tuple[str, int]] = {}
    auto_hex, auto_batch_ns = emit_all_auto()
    experiments = []
    for label, kind, ka, kb, args, mem, expected in specs:
        if ka not in AUTO_PROGRAMS and kb not in AUTO_PROGRAMS:
            a_hex, b_hex, emit_ns = emit_handwritten_pair(ka, kb)
            handwritten_cache[ka] = (a_hex, emit_ns)
            handwritten_cache[kb] = (b_hex, emit_ns)
            emit_scope, control_emit_ns = "per_pair", 0
        else:
            a_hex = auto_hex[ka] if ka in AUTO_PROGRAMS else handwritten_cache[ka][0]
            b_hex = auto_hex[kb] if kb in AUTO_PROGRAMS else handwritten_cache[kb][0]
            emit_ns = auto_batch_ns
            emit_scope = f"shared_{len(AUTO_PROGRAMS)}_program_verified_batch"
            control_emit_ns = 0
            for name in (ka, kb):
                if name not in AUTO_PROGRAMS:
                    emit_scope += "_plus_control"
                    control_emit_ns = handwritten_cache[name][1]
        rep, bench_ns = bench(a_hex, b_hex, args, mem=mem, reps=256, pairs=24)
        if rep["value"] != expected:
            raise RuntimeError(f"{label} return value mismatch: got {rep['value']} != expected {expected}")
        experiments.append(
            summarize(label, kind, emit_scope, a_hex, b_hex, rep, emit_ns, bench_ns, cpu, control_emit_ns)
        )

    print(json.dumps({"core": cpu, "experiments": experiments}, indent=2))


if __name__ == "__main__":
    main()
