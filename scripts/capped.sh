#!/usr/bin/env bash
# Memory- and time-cap wrapper for local Disp runs (prevents native evaluator OOMs from
# stalling or killing the host). Uses `systemd-run --user --scope` on Linux when available
# and not under CI; passes through cleanly on CI, macOS, containers without a user bus, or
# when already running inside a caller-provided `systemd-run --user --scope`.
#
# Env overrides:
#   DISP_NO_CAP=1     disable wrapping completely
#   DISP_MEM_MAX=6G   systemd MemoryMax (default: 6G)
#   DISP_SWAP_MAX=0   systemd MemorySwapMax (default: 0, fail fast on MemoryMax without swap churn)
#   DISP_TIMEOUT=600  timeout in seconds (default: 600; 0 disables timeout)
set -euo pipefail

if [ "$#" -eq 0 ]; then
  echo "usage: $0 <command> [args...]" >&2
  exit 2
fi

if [ "${DISP_NO_CAP:-0}" = "1" ] || [ "${DISP_CAPPED:-0}" = "1" ] || [ -n "${CI:-}" ]; then
  exec "$@"
fi

# Already inside an explicit `systemd-run --user --scope`: honor the caller's cap & timeout.
if [ -r /proc/self/cgroup ] && grep -q '/run-[^/]*\.scope$' /proc/self/cgroup 2>/dev/null; then
  exec "$@"
fi

MEM_MAX="${DISP_MEM_MAX:-6G}"
SWAP_MAX="${DISP_SWAP_MAX:-0}"
TIMEOUT_SECS="${DISP_TIMEOUT:-600}"

CMD=("$@")
if [ "$TIMEOUT_SECS" != "0" ] && command -v timeout >/dev/null 2>&1; then
  CMD=(timeout "${TIMEOUT_SECS}s" "${CMD[@]}")
fi

export DISP_CAPPED=1
if command -v systemd-run >/dev/null 2>&1 && systemd-run --user --scope -q true 2>/dev/null; then
  exec systemd-run --user --scope -q \
    -p "MemoryMax=${MEM_MAX}" \
    -p "MemorySwapMax=${SWAP_MAX}" \
    -- "${CMD[@]}"
fi

exec "${CMD[@]}"
