#!/usr/bin/env python
"""Phase 2/5 x86-64 hardware control benchmark & lifetime break-even check.

Emits handwritten x86-64 control loops (corresponding to the verified Phase 5 `triple_x`/`five_x`
strength-reduction identities and Phase 2 4x-unrolled balanced array sum) through Disp's own
`lib/x86/emit.disp`, checks instruction encoding with `x86_verify_encoded`, and runs paired AB/BA
hardware cycle measurements via `disp-boot bench-x86`.
"""

from fractions import Fraction
import json
import os
from pathlib import Path
from statistics import median, quantiles
import subprocess
from time import perf_counter_ns

ROOT = Path(__file__).resolve().parents[1]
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
open use raw "lib/flywheel/elf_audit.disp"

let emit := {code} => {
	let bytes := x86_emit(code)
	if (x86_verify_encoded(code, bytes)) { image_hex(bytes) } else { "" }
}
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
}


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


def emit_pair(name_a: str, name_b: str) -> tuple[str, str, int]:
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
    t0 = perf_counter_ns()
    r = subprocess.run(
        [
            "systemd-run", "--user", "--scope", "-q",
            "-p", "MemoryMax=3G", "-p", "MemorySwapMax=256M",
            "timeout", "120s", str(DISP), "run", "-e", prog,
        ],
        cwd=ROOT,
        env=dict(os.environ, DISP_ROOT=str(ROOT)),
        text=True,
        capture_output=True,
    )
    elapsed = perf_counter_ns() - t0
    if r.returncode != 0:
        raise RuntimeError(f"x86 emit failed for {name_a}/{name_b}:\n{r.stdout}\n{r.stderr}")
    out = dict(line.split("=", 1) for line in r.stdout.splitlines() if "=" in line)
    if not out.get("a") or not out.get("b"):
        raise RuntimeError(f"x86_verify_encoded rejected {name_a} or {name_b}")
    return out["a"], out["b"], elapsed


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


def summarize(label: str, a_hex: str, b_hex: str, rep: dict, emit_ns: int, bench_ns: int, cpu: int) -> dict:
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
    # Note: readiness_ns covers incremental emit + encode-check + hardware bench for this pair
    # (does not include upstream Disp semantic proof time).
    readiness_ns = emit_ns + bench_ns
    crossover = strict_crossover(readiness_ns, saving_ns) if reliable else None
    return {
        "benchmark": label,
        "kind": "handwritten_control_loop_encoded_via_disp",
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
        "incremental_emit_ms": round(emit_ns / 1e6, 2),
        "bench_ms": round(bench_ns / 1e6, 2),
        "strict_breakeven_calls_emit_plus_bench": crossover,
        "raw_deltas_cycles": deltas,
    }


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
    arr_ref = sum(arr259) & 0xFFFFFFFF

    specs = [
        ("cegis_triple_imul_vs_lea_256", "triple_imul", "triple_lea", [7, 256, 0, 0], None, x_ref),
        ("cegis_five_imul_vs_lea_256", "five_imul", "five_lea", [7, 256, 0, 0], None, y_ref),
        ("phase2_array259_scalar_vs_unroll4_bal", "arr_scalar", "arr_unroll4", [0, 0, 0, 0], arr259, arr_ref),
    ]

    experiments = []
    for label, ka, kb, args, mem, expected in specs:
        a_hex, b_hex, emit_ns = emit_pair(ka, kb)
        rep, bench_ns = bench(a_hex, b_hex, args, mem=mem, reps=256, pairs=24)
        if rep["value"] != expected:
            raise RuntimeError(f"{label} return value mismatch: got {rep['value']} != expected {expected}")
        experiments.append(summarize(label, a_hex, b_hex, rep, emit_ns, bench_ns, cpu))

    print(json.dumps({"core": cpu, "experiments": experiments}, indent=2))


if __name__ == "__main__":
    main()
