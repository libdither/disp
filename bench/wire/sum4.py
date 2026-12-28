"""Replay the sum4 certificates, then compare their exact instruction bytes."""

from fractions import Fraction
import json
import os
from pathlib import Path
from statistics import median, quantiles
import subprocess
from time import perf_counter_ns


ROOT = Path(__file__).resolve().parents[2]
DISP = os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp"
BOOT = ROOT / "boot/disp-boot/target/release/disp-boot"
if not BOOT.exists() and "CARGO_TARGET_DIR" in os.environ:
    BOOT = Path(os.environ["CARGO_TARGET_DIR"]) / "release/disp-boot"

SUITE = "lib/wire/sum4.test.disp"
EXTRACT = """
open use "lib/surface.disp"
open use "lib/wire/sum4.disp"
open use raw "lib/x86/verify.disp"
open use raw "lib/legacy_compiler/flywheel/elf_audit.disp"
let emit := {code, bytes} => if (x86_verify_encoded(code, bytes)) { image_hex(bytes) } else { "" }
let left_hex := emit(sum4_x86_left, sum4_bytes_left)
let bal_hex := emit(sum4_x86_bal, sum4_bytes_bal)
"""
MAX = 2**32 - 1
CASES = {"zero": [0] * 4, "carry": [MAX, 1, 0, 0], "max": [MAX] * 4}
PAIRS = 12


def run(*args):
    start = perf_counter_ns()
    process = subprocess.run(
        ["systemd-run", "--user", "--scope", "-q", "-p", "MemoryMax=3G",
         "-p", "MemorySwapMax=256M", "timeout", "360s", *args],
        cwd=ROOT, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
    )
    if process.returncode:
        raise SystemExit(f"{args[1]} exited {process.returncode}\n{process.stdout}")
    return process.stdout, perf_counter_ns() - start


def replay():
    log, verify = run(DISP, "test", "--verify", "--profile", SUITE)
    passed = next(line for line in log.splitlines() if line.startswith(f"PASS {SUITE} "))
    tests = [line.split() for line in log.splitlines() if line.startswith("test_ns ")]
    slowest = max((int(end) - int(start), int(i)) for _, _, i, start, end in tests)
    text, extract = run(DISP, "run", "--print=left_hex,bal_hex", "-e", EXTRACT)
    values = dict(line.split(" = ", 1) for line in text.splitlines() if " = " in line)
    codes = [bytes.fromhex(json.loads(values[key])) for key in ("left_hex", "bal_hex")]
    if not all(codes) or codes[0] == codes[1]:
        raise ValueError("expected two distinct, nonempty programs")
    return codes, dict(suite=passed, verify_ns=verify, extract_ns=extract,
                       slowest_test=slowest[1], slowest_ns=slowest[0])


def counter_hz(cpu, kind):
    # APERF counts actual core cycles (sampled cpufreq is an estimate). TSC uses its fixed rate.
    base = Path(f"/sys/devices/system/cpu/cpu{cpu}")
    if "COUNTER_HZ" in os.environ:
        return Fraction(os.environ["COUNTER_HZ"])
    path = base / ("cpufreq/scaling_cur_freq" if kind == "rdpru_aperf" else "tsc_freq_khz")
    if not path.exists():
        raise SystemExit(f"Set COUNTER_HZ for {kind} on this host")
    return Fraction(int(path.read_text().strip()) * 1000)


def strict_crossover(setup_ns: int, saving_ns: Fraction):
    if saving_ns <= 0:
        return None
    ratio = Fraction(setup_ns) / saving_ns
    return ratio.numerator // ratio.denominator + 1


def measure(codes):
    cpu = min(os.sched_getaffinity(0))
    os.sched_setaffinity(0, {cpu})
    samples, rates, rows = [], [], {}
    start = perf_counter_ns()
    for name, args in CASES.items():
        text, _ = run(BOOT, "bench-x86", *(code.hex() for code in codes),
                      "--args=" + ",".join(map(str, args)), "--mem=7,19",
                      f"--pairs={PAIRS}", "--samples=33", "--reps=4096")
        data = json.loads(text)
        pairs = data["pairs"]
        if data["value"] != (sum(args) & MAX) or data["mem_out"] != [7, 19]:
            raise ValueError(f"wrong native result for {name}")
        if [p["order"] for p in pairs] != ["AB", "BA"] * (PAIRS // 2):
            raise ValueError("unexpected benchmark order")
        samples.extend(pairs)
        rates.append(counter_hz(cpu, data["counter_kind"]))
        rows[name] = [p["delta_cycles"] for p in pairs]
    elapsed = perf_counter_ns() - start
    deltas = [p["delta_cycles"] for p in samples]
    lower, _, upper = quantiles(deltas, n=4)
    noise = median(max(p[s]["iqr_cycles"] for s in "ab") for p in samples)
    # Demand a saving above noise for both orders and each workload.
    reliable = lower > noise and all(median(row[i::2]) > noise
                                     for row in rows.values() for i in (0, 1))
    hz = median(rates)
    ghz = float(hz) / 1e9
    cycles = [median(p[s]["median_cycles"] for p in samples) for s in "ab"]
    med_delta = median(deltas)
    saving_frac = Fraction(str(med_delta)) * Fraction(10**9) / hz
    per_input = {}
    for name, row in rows.items():
        q1, q2, q3 = quantiles(row, n=4)
        per_input[name] = dict(
            median_delta_cycles=median(row),
            quartiles_cycles=[q1, q2, q3],
            raw_deltas_cycles=row,
        )
    summary = dict(cpu=data["cpu_id"], core=cpu, counter=data["counter_kind"],
                   estimated_ghz=ghz, freq_note="sampled_cpufreq_estimate",
                   bench_ns=elapsed, pairs_per_input=PAIRS,
                   median_cycles=cycles,
                   paired_delta_cycles={name: median(row) for name, row in rows.items()},
                   per_workload=per_input,
                   median_delta_cycles=med_delta, quartiles=[lower, upper],
                   median_iqr_cycles=noise,
                   call_ns=[c / ghz for c in cycles],
                   paired_saving_ns=float(saving_frac))
    return summary, reliable, saving_frac


def main():
    codes, replay_cost = replay()
    bench, reliable, saving_frac = measure(codes)
    # Retaining the installed left fold is free. Charge replay and search to switching.
    setup = replay_cost["verify_ns"] + replay_cost["extract_ns"] + bench["bench_ns"]
    a = bench["call_ns"][0]
    saving = float(saving_frac)
    crossover = strict_crossover(setup, saving_frac) if reliable else None
    lifetime = {}
    for h in (1, 1_000_000_000):
        net_delta = setup - h * saving
        lifetime[h] = dict(left_ns=h * a, balanced_ns=h * a + net_delta,
                           net_delta_ns=net_delta,
                           keep="balanced" if crossover and h >= crossover else "left")
    print(json.dumps(dict(**replay_cost, **bench, order=["left", "balanced"],
                          hex=[c.hex() for c in codes],
                          bytes=list(map(len, codes)), ready_ns=[0, setup],
                          break_even_calls=crossover or "no break-even point",
                          lifetime=lifetime), indent=2))


if __name__ == "__main__":
    main()
