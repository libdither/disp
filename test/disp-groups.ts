/// Shared group partition & LPT shard helpers for `lib/**/*.test.disp` (`test/disp.test.ts`).
///
/// Every `.test.disp` file under `lib/` belongs to exactly one of four base groups:
///   - `x86`        : `lib/x86/*.test.disp` (sub-groups: `x86-proofs` = `proofs*.test.disp`, `x86-runtime` = rest)
///   - `wasm`       : `lib/wasm/*.test.disp` (sub-groups: `wasm-proofs` = `proofs*.test.disp`, `wasm-runtime` = rest)
///   - `presheaves` : presheaf / cubical / path / bridge / world tests
///   - `lang`       : all remaining language, syntax, frontend, stdlib, search, and theory suites

import { readdirSync } from "node:fs"
import { join } from "node:path"

export type DispBaseGroup = "x86" | "wasm" | "presheaves" | "lang"
export type DispTestGroup =
  | "all"
  | DispBaseGroup
  | "x86-proofs"
  | "x86-runtime"
  | "wasm-proofs"
  | "wasm-runtime"

export const BASE_GROUPS: readonly DispBaseGroup[] = ["x86", "wasm", "presheaves", "lang"]

export const VALID_GROUPS: ReadonlySet<DispTestGroup> = new Set([
  "all",
  "x86",
  "x86-proofs",
  "x86-runtime",
  "wasm",
  "wasm-proofs",
  "wasm-runtime",
  "presheaves",
  "lang",
])

export const PRESHEAF_TEST_FILES: ReadonlySet<string> = new Set([
  "tests/bridge_ua_binnat.test.disp",
  "tests/contextual_worlds.test.disp",
  "tests/cubical.test.disp",
  "tests/path.test.disp",
  "tests/presheaf.test.disp",
  "tests/presheaf_ext.test.disp",
  "tests/presheaf_laws.test.disp",
])

/// Total map from every `lib/`-relative `.test.disp` path to its unique base group.
export function dispTestGroupOf(relPath: string): DispBaseGroup {
  if (relPath.startsWith("x86/")) return "x86"
  if (relPath.startsWith("wasm/")) return "wasm"
  if (
    PRESHEAF_TEST_FILES.has(relPath) ||
    relPath.startsWith("presheaf/") ||
    relPath.startsWith("worlds/")
  ) {
    return "presheaves"
  }
  return "lang"
}

export function isTargetProofTest(relPath: string): boolean {
  const base = relPath.split("/").pop() ?? relPath
  return base.startsWith("proofs")
}

/// Filter `allFiles` (`lib/`-relative) by `DISP_TEST_GROUP` (comma-separated allowed, default `"all"`).
export function filterDispTestFiles(allFiles: readonly string[], groupSpec?: string): string[] {
  const raw = (groupSpec ?? "all").trim()
  if (!raw || raw === "all") return [...allFiles]
  const groups = raw.split(",").map(s => s.trim()).filter(Boolean) as DispTestGroup[]
  for (const g of groups) {
    if (!VALID_GROUPS.has(g)) {
      throw new Error(`Invalid DISP_TEST_GROUP '${g}' (expected one of: ${[...VALID_GROUPS].join(", ")})`)
    }
  }
  if (groups.includes("all")) return [...allFiles]
  const wanted = new Set(groups)
  return allFiles.filter(f => {
    const base = dispTestGroupOf(f)
    if (wanted.has(base)) return true
    if (base === "x86") {
      return isTargetProofTest(f) ? wanted.has("x86-proofs") : wanted.has("x86-runtime")
    }
    if (base === "wasm") {
      return isTargetProofTest(f) ? wanted.has("wasm-proofs") : wanted.has("wasm-runtime")
    }
    return false
  })
}

/// Recursively find all `*.test.disp` files under `libDir`, returned sorted and `lib/`-relative.
export function findDispTestFiles(libDir: string, rel = ""): string[] {
  const entries = readdirSync(libDir, { withFileTypes: true })
  const out: string[] = []
  for (const e of entries) {
    const p = rel ? `${rel}/${e.name}` : e.name
    if (e.isDirectory()) out.push(...findDispTestFiles(join(libDir, e.name), p))
    else if (e.name.endsWith(".test.disp")) out.push(p)
  }
  return rel ? out : out.sort()
}

/// Relative runtime weights (measured CI cold seconds) for LPT sharding so CI shards
/// finish evenly instead of stacking heavy proof files onto one shard.
export const FILE_WEIGHTS: Record<string, number> = {
  "tests/presheaf_ext.test.disp": 545,
  "search/repr_binnat.test.disp": 520,
  "x86/proofs.test.disp": 430,
  "tests/cubical.test.disp": 350,
  "wasm/proofs_loops.test.disp": 305,
  "x86/proofs_fo.test.disp": 290,
  "tests/presheaf.test.disp": 280,
  "wasm/proofs.test.disp": 275,
  "tests/bridge_ua_binnat.test.disp": 220,
  "x86/proofs_pcm.test.disp": 180,
  "tests/presheaf_laws.test.disp": 150,
  "search/repr_difflist.test.disp": 110,
  "bench/verify_pilot.test.disp": 110,
  "domain.test.disp": 100,
  "search/refine.test.disp": 95,
  "search/scorer.test.disp": 70,
  "std.test.disp": 70,
  "tests/contextual_worlds.test.disp": 55,
  "x86/proofs_opt.test.disp": 50,
  "tests/posthoc_check.test.disp": 45,
  "tests/core_stack.test.disp": 35,
  "tests/path.test.disp": 30,
  "x86/u64_sim.test.disp": 30,
  "wasm/wasm.test.disp": 15,
  "theories/theories.test.disp": 10,
  "syntax/lens_proofs.test.disp": 10,
}

export function lptShard(files: readonly string[], idx1: number, count: number): string[] {
  if (count <= 1) return [...files]
  const buckets: string[][] = Array.from({ length: count }, () => [])
  const loads = new Array<number>(count).fill(0)
  const weighted = [...files].sort((a, b) => (FILE_WEIGHTS[b] ?? 5) - (FILE_WEIGHTS[a] ?? 5) || a.localeCompare(b))
  for (const f of weighted) {
    let best = 0
    for (let i = 1; i < count; i++) if (loads[i]! < loads[best]!) best = i
    buckets[best]!.push(f)
    loads[best]! += FILE_WEIGHTS[f] ?? 5
  }
  return buckets[idx1 - 1]!.sort()
}
