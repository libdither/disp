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
  /// Source file path hint (when known), enabling automatic target extraction by the meta-optimizer.
  sourcePath?: string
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
  /// Sampled concrete Disp argument tuples (canonical ternary strings) per definition name.
  traces?: Record<string, string[][]>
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
        ...(parsed.traces && typeof parsed.traces === "object" ? { traces: parsed.traces } : {}),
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
  counts: ReadonlyMap<string, { calls: number; inclusiveSteps: number; selfSteps?: number; sourcePath?: string }>,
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
        ...(st.sourcePath || prev.sourcePath ? { sourcePath: st.sourcePath ?? prev.sourcePath } : {}),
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
        ...(st.sourcePath ? { sourcePath: st.sourcePath } : {}),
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

/// Record bounded deduplicated concrete argument-tuple traces (ternary strings) for a definition
/// so the meta-optimizer can Red-team and benchmark hot functions on real observed inputs.
export function recordProfileTraces(
  defName: string,
  tuplesTernary: readonly (readonly string[])[],
  opts: { path?: string; maxTuples?: number; maxTernaryLen?: number } = {},
): ProfileCacheData {
  const path = opts.path ?? DEFAULT_PROFILE_CACHE_PATH
  const maxTuples = opts.maxTuples ?? 8
  const maxTernaryLen = opts.maxTernaryLen ?? 16384
  const data = loadProfileCache(path)
  const traces = data.traces ?? (data.traces = {})
  const existing = traces[defName] ?? []
  const seen = new Set(existing.map(t => JSON.stringify(t)))
  for (const tup of tuplesTernary) {
    if (existing.length >= maxTuples) break
    if (tup.some(s => s.length > maxTernaryLen)) continue
    const key = JSON.stringify(tup)
    if (seen.has(key)) continue
    seen.add(key)
    existing.push([...tup])
  }
  traces[defName] = existing
  saveProfileCache(data, path)
  return data
}

export interface RankedHotDef {
  name: string
  sourcePath?: string
  calls: number
  inclusiveSteps: number
  estDeltaNsPerCall: number
  estTotalSavingsMs: number
  traces?: string[][]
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
    const tr = data.traces?.[d.name]
    ranked.push({
      name: d.name,
      ...(d.sourcePath ? { sourcePath: d.sourcePath } : {}),
      calls: d.calls,
      inclusiveSteps: d.inclusiveSteps,
      estDeltaNsPerCall: Number(estDeltaNsPerCall.toFixed(1)),
      estTotalSavingsMs: Number(estTotalSavingsMs.toFixed(3)),
      ...(tr && tr.length > 0 ? { traces: tr } : {}),
    })
  }
  ranked.sort((a, b) => b.estTotalSavingsMs - a.estTotalSavingsMs || b.inclusiveSteps - a.inclusiveSteps)
  return ranked
}

/// Encode top ranked profile entries + hydrated trace argument tuples into a Disp list:
///   `List(Pair(name_str, Pair(source_path_str, Pair(calls_nat, Pair(est_savings_us_nat, List(List(Tree)))))))`
/// for direct consumption by `IO.read_profile` inside Disp meta-optimizer programs.
export function encodeProfileForDisp<H>(
  session: { leaf(): H; fork(l: H, r: H): H; loadTernary(t: string): H },
  codec: { encodeStr(s: string): H; encodeNat(n: number | bigint): H; encodeList(xs: H[]): H },
  opts: { path?: string; limit?: number } = {},
): H {
  const data = loadProfileCache(opts.path ?? DEFAULT_PROFILE_CACHE_PATH)
  const ranked = rankHotDefsFromProfile(data).slice(0, opts.limit ?? 32)
  const rows: H[] = []
  for (const r of ranked) {
    const traceTuples: H[] = []
    if (r.traces) {
      for (const tup of r.traces) {
        try {
          const hs = tup.map(t => session.loadTernary(t))
          traceTuples.push(codec.encodeList(hs))
        } catch {
          // Ignore unreadable trace entry
        }
      }
    }
    const savingsUs = Math.min(50_000, Math.max(0, Math.round(r.estTotalSavingsMs * 1000)))
    const callsCapped = Math.min(50_000, Math.max(0, Math.round(r.calls)))
    rows.push(
      session.fork(
        codec.encodeStr(r.name),
        session.fork(
          codec.encodeStr(r.sourcePath ?? ""),
          session.fork(
            codec.encodeNat(callsCapped),
            session.fork(codec.encodeNat(savingsUs), codec.encodeList(traceTuples)),
          ),
        ),
      ),
    )
  }
  return codec.encodeList(rows)
}
