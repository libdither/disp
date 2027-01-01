#!/usr/bin/env python
"""Serialized quiet-host measurement queue runner for bench/suite/.

Ensures timed benchmark campaigns never run concurrently with each other or
while coding/build swarms are saturating the host CPU or RAM.
"""

from __future__ import annotations

import argparse
import datetime as dt
import fcntl
import json
import os
from pathlib import Path
import subprocess
import sys
import time
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
else:
    from . import schema

DEFAULT_LOCK_PATH = Path("/tmp/disp-bench-measure.lock")
DEFAULT_LOG_PATH = Path("/tmp/disp-bench-measure-queue.jsonl")


def read_host_telemetry() -> dict[str, Any]:
    load1: float | None = None
    try:
        load1 = round(os.getloadavg()[0], 2)
    except OSError:
        pass
    mem_avail_mb: int | None = None
    try:
        for ln in Path("/proc/meminfo").read_text().splitlines():
            if ln.startswith("MemAvailable:"):
                mem_avail_mb = int(ln.split()[1]) // 1024
                break
    except OSError:
        pass
    governor: str | None = None
    gov_p = Path("/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor")
    if gov_p.is_file():
        try:
            governor = gov_p.read_text().strip()
        except OSError:
            pass
    return {"load1": load1, "mem_avail_mb": mem_avail_mb, "governor": governor}


def check_host_ready(
    telemetry: dict[str, Any],
    *,
    max_load: float,
    min_free_mem_mb: int,
    allow_powersave: bool,
) -> tuple[bool, list[str]]:
    reasons: list[str] = []
    load1 = telemetry.get("load1")
    if load1 is not None and load1 > max_load:
        reasons.append(f"load1={load1:.2f} > max_load={max_load:.2f}")
    mem_mb = telemetry.get("mem_avail_mb")
    if mem_mb is not None and mem_mb < min_free_mem_mb:
        reasons.append(f"mem_avail_mb={mem_mb} < min_free_mem_mb={min_free_mem_mb}")
    gov = telemetry.get("governor")
    if not allow_powersave and gov == "powersave":
        reasons.append("governor=powersave")
    return len(reasons) == 0, reasons


def wait_for_quiet_host(
    *,
    max_load: float,
    min_free_mem_mb: int,
    wait_s: float,
    poll_s: float = 5.0,
    allow_powersave: bool = False,
) -> tuple[bool, dict[str, Any], list[str]]:
    deadline = time.monotonic() + max(0.0, wait_s)
    while True:
        tel = read_host_telemetry()
        ok, reasons = check_host_ready(
            tel,
            max_load=max_load,
            min_free_mem_mb=min_free_mem_mb,
            allow_powersave=allow_powersave,
        )
        if ok:
            return True, tel, []
        rem = deadline - time.monotonic()
        if rem <= 0:
            return False, tel, reasons
        print(
            f"[queue] waiting for quiet host ({'; '.join(reasons)}; {rem:.0f}s left)",
            file=sys.stderr,
        )
        time.sleep(min(poll_s, rem))


def run_serialized(
    cmd: list[str],
    *,
    lock_path: Path = DEFAULT_LOCK_PATH,
    log_path: Path = DEFAULT_LOG_PATH,
    max_load: float = 1.0,
    min_free_mem_mb: int = 2048,
    wait_s: float = 0.0,
    poll_s: float = 5.0,
    allow_powersave: bool = False,
    allow_noisy: bool = False,
    nonblocking_lock: bool = False,
) -> int:
    lock_path.parent.mkdir(parents=True, exist_ok=True)
    with lock_path.open("a+") as lfh:
        flags = fcntl.LOCK_EX | (fcntl.LOCK_NB if nonblocking_lock else 0)
        try:
            fcntl.flock(lfh.fileno(), flags)
        except BlockingIOError:
            print(f"[queue] ERROR: another measurement campaign holds {lock_path}", file=sys.stderr)
            return 3

        lfh.seek(0)
        lfh.truncate()
        lfh.write(f"pid={os.getpid()} started={dt.datetime.now(dt.timezone.utc).isoformat()}\n")
        lfh.flush()

        try:
            if not allow_noisy:
                ok, tel, reasons = wait_for_quiet_host(
                    max_load=max_load,
                    min_free_mem_mb=min_free_mem_mb,
                    wait_s=wait_s,
                    poll_s=poll_s,
                    allow_powersave=allow_powersave,
                )
                if not ok:
                    print(
                        f"[queue] ERROR: host not quiet ({'; '.join(reasons)}); pass --wait-quiet-s or --allow-noisy",
                        file=sys.stderr,
                    )
                    return 2
            else:
                tel = read_host_telemetry()

            started = dt.datetime.now(dt.timezone.utc).isoformat()
            t0 = time.monotonic()
            child_env = dict(os.environ)
            # Strip NixOS python wrapper's nix-ld LD_LIBRARY_PATH so Nix-wrapped toolchains (e.g. swiftc) keep their own ICU/rpath.
            if child_env.get("LD_LIBRARY_PATH") and child_env.get("LD_LIBRARY_PATH") == child_env.get("NIX_LD_LIBRARY_PATH"):
                child_env.pop("LD_LIBRARY_PATH", None)
            proc = subprocess.run(cmd, env=child_env)
            elapsed = round(time.monotonic() - t0, 3)
            rec = {
                "started_at": started,
                "elapsed_s": elapsed,
                "exit_code": proc.returncode,
                "host_before": tel,
                "host_after": read_host_telemetry(),
                "cmd": cmd,
            }
            try:
                log_path.parent.mkdir(parents=True, exist_ok=True)
                with log_path.open("a", encoding="utf-8") as lg:
                    lg.write(json.dumps(rec, separators=(",", ":")) + "\n")
            except OSError:
                pass
            return proc.returncode
        finally:
            fcntl.flock(lfh.fileno(), fcntl.LOCK_UN)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Serialized quiet-host measurement queue for bench/suite/.")
    ap.add_argument("--lock-path", type=Path, default=DEFAULT_LOCK_PATH)
    ap.add_argument("--log-path", type=Path, default=DEFAULT_LOG_PATH)
    ap.add_argument("--max-load", type=float, default=1.0, help="Max 1-min load average before starting (default: 1.0)")
    ap.add_argument("--min-free-mem-mb", type=int, default=2048, help="Min MemAvailable MiB (default: 2048)")
    ap.add_argument("--wait-quiet-s", type=float, default=0.0, help="Seconds to wait for quiet host (default: 0)")
    ap.add_argument("--poll-s", type=float, default=5.0, help="Polling interval while waiting (default: 5)")
    ap.add_argument("--allow-powersave", action="store_true")
    ap.add_argument("--allow-noisy", action="store_true")
    ap.add_argument("--nonblocking", action="store_true", help="Fail immediately (rc=3) if lock is held")
    ap.add_argument("cmd", nargs=argparse.REMAINDER, help="Command after '--' (defaults to runner.py)")
    args = ap.parse_args(argv)

    cmd = list(args.cmd)
    if cmd and cmd[0] == "--":
        cmd = cmd[1:]
    if not cmd:
        ap.error("missing command after '--'")

    return run_serialized(
        cmd,
        lock_path=args.lock_path,
        log_path=args.log_path,
        max_load=args.max_load,
        min_free_mem_mb=args.min_free_mem_mb,
        wait_s=args.wait_quiet_s,
        poll_s=args.poll_s,
        allow_powersave=args.allow_powersave,
        allow_noisy=args.allow_noisy,
        nonblocking_lock=args.nonblocking,
    )


if __name__ == "__main__":
    raise SystemExit(main())
