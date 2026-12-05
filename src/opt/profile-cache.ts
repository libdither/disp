/// Persistent execution profile cache (`.disp-cache/profiles.json`) for profile-driven
/// flywheel admission (`N * ΔT > C_ver`).
///
/// Records real call counts and inclusive/self reduction steps observed during runs/tests
/// so `opt:build` can rank hot definitions and decide break-even compilation/certification
/// from measured workload counts instead of hardcoded target lists or magic scale factors.

import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = join(HERE, "..", "..")

export const DEFAULT_PROFILE_CACHE_PATH = join(REPO, ".disp-cache", "profiles.json")

export interface ProfiledDefStats {
  name: string
  /// Cumulative call count across recorded sessions/workloads.
  calls: number
  /// Cumulative inclusive Disp reduction steps.
  inclusiveSteps: number
  /// Cumulative self Disp reduction steps.
  selfSteps: number
  /// Number of recorded workload samples contributing to this entry.
  samples: number
  /// Last workload label that observed this definition.
  lastWorkload: string
  updatedAt: string
}

export interface ProfileCacheData {
  schemaVersion: 1
  workloads: Record<string, { runs: number; lastRunAt: string }>
  defs: Record<string, ProfiledDefStats>
}

export function loadProfileCache(path: string = DEFAULT_PROFILE_CACHE_PATH): ProfileCacheData {
  const abs = resolve(path)
  if (!existsSync(abs)) {
    return { schemaVersion: 1, workloads: {}, defs: {} }
  }
  try {
    const parsed = JSON.parse(readFileSync(abs, "utf-8")) as Partial<ProfileCacheData>
    if (parsed.schemaVersion === 1 && parsed.defs && typeof parsed.defs === "object") {
      return {
        schemaVersion: 1,
        workloads: parsed.workloads && typeof parsed.workloads === "object" ? parsed.workloads : {},
        defs: parsed.defs,
      }
    }
  } catch {
    // Ignore corrupted cache and return empty
  }
  return { schemaVersion: 1, workloads: {}, defs: {} }
}

export function saveProfileCache(data: ProfileCacheData, path: string = DEFAULT_PROFILE_CACHE_PATH): void {
  const abs = resolve(path)
  mkdirSync(dirname(abs), { recursive: true })
  writeFileSync(abs, JSON.stringify(data, null, 2) + "\n")
}

/// Merge a newly profiled workload's per-def counts into `.disp-cache/profiles.json`.
export function mergeProfileSnapshot(
  workload: string,
  counts: ReadonlyMap<string, { calls: number; inclusiveSteps: number; selfSteps?: number }>,
  path: string = DEFAULT_PROFILE_CACHE_PATH,
): ProfileCacheData {
  const data = loadProfileCache(path)
  const now = new Date().toISOString()
  const prevW = data.workloads[workload]
  data.workloads[workload] = { runs: (prevW?.runs ?? 0) + 1, lastRunAt: now }

  for (const [name, st] of counts) {
    if (st.calls <= 0 && st.inclusiveSteps <= 0) continue
    const prev = data.defs[name]
    if (prev) {
      data.defs[name] = {
        name,
        calls: prev.calls + st.calls,
        inclusiveSteps: prev.inclusiveSteps + st.inclusiveSteps,
        selfSteps: prev.selfSteps + (st.selfSteps ?? 0),
        samples: prev.samples + 1,
        lastWorkload: workload,
        updatedAt: now,
      }
    } else {
      data.defs[name] = {
        name,
        calls: st.calls,
        inclusiveSteps: st.inclusiveSteps,
        selfSteps: st.selfSteps ?? 0,
        samples: 1,
        lastWorkload: workload,
        updatedAt: now,
      }
    }
  }
  saveProfileCache(data, path)
  return data
}

export interface RankedHotDef {
  name: string
  calls: number
  inclusiveSteps: number
  estDeltaNsPerCall: number
  estTotalSavingsMs: number
}

/// Rank profiled definitions by projected total latency savings (`calls * ΔT`),
/// estimating `nsPerDispStep` (default ~75 ns/step on eager reducer) minus predicted JIT latency.
export function rankHotDefsFromProfile(
  data: ProfileCacheData,
  opts: { nsPerDispStep?: number; defaultJitNs?: number; minCalls?: number } = {},
): RankedHotDef[] {
  const nsPerStep = opts.nsPerDispStep ?? 75
  const defaultJitNs = opts.defaultJitNs ?? 40
  const minCalls = opts.minCalls ?? 1
  const ranked: RankedHotDef[] = []
  for (const d of Object.values(data.defs)) {
    if (d.calls < minCalls) continue
    const stepsPerCall = d.inclusiveSteps / d.calls
    const estDeltaNsPerCall = Math.max(0, stepsPerCall * nsPerStep - defaultJitNs)
    const estTotalSavingsMs = (d.calls * estDeltaNsPerCall) / 1e6
    ranked.push({
      name: d.name,
      calls: d.calls,
      inclusiveSteps: d.inclusiveSteps,
      estDeltaNsPerCall: Number(estDeltaNsPerCall.toFixed(1)),
      estTotalSavingsMs: Number(estTotalSavingsMs.toFixed(3)),
    })
  }
  ranked.sort((a, b) => b.estTotalSavingsMs - a.estTotalSavingsMs || b.inclusiveSteps - a.inclusiveSteps)
  return ranked
}
