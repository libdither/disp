/// Content-addressed refinement store keyed by `(specHash, target, objective)`.
///
/// Separates git-tracked source (Tier 0 specs + Tier 1 readable Disp + certified rules) from
/// Tier 1/2 realized views and proof receipts across the compression/speed curve:
///   1. Rules / recipes (git source)
///   2. Proof-carrying IR (`objects/<viewHash>.json`: target code + proof receipt)
///   3. Kernel check cache (`verifiedByKernelHash` stamped against current kernel digest)
///   4. Optional pre-compiled target blob (`blobB64`, instant load)
///
/// Keyed by DAG-memoized Merkle SHA-256 of the spec's Disp tree, so editing one definition
/// invalidates only that definition's hash, and multiple objectives (`x86-latency`,
/// `wasm-compact`, `disp-steps`, `spacetime-heat`, `spacetime-wires`) coexist in one Pareto
/// frontier per spec.

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readdirSync, readFileSync, unlinkSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import type { Session } from "../eval/types.js"
import { spacetimeBackend } from "../eval/spacetime.js"
import { findMainCheckoutRoot } from "../eval/worktree.js"
import {
  isKernelTrusted,
  provenanceFromCertKind,
  trustTierOfCertKind,
  type CertKind,
  type ProvenanceRecord,
  type TrustTier,
} from "../core/provenance.js"

export type { CertKind, ProvenanceRecord, TrustTier }
export { isKernelTrusted }

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = join(HERE, "..", "..")

export const DEFAULT_STORE_DIR = join(REPO, ".disp-cache", "refinements")

/// Resolve the read-side RefinementStore directory: explicit `storeDir` wins, then local
/// `.disp-cache/refinements`, then the main checkout's `.disp-cache/refinements` in a worktree.
export function resolveReadStoreDir(storeDir?: string): string {
  if (storeDir) return resolve(storeDir)
  if (existsSync(join(DEFAULT_STORE_DIR, "index.json"))) return DEFAULT_STORE_DIR
  const main = findMainCheckoutRoot(REPO)
  if (main) {
    const mainStore = join(main, ".disp-cache", "refinements")
    if (existsSync(join(mainStore, "index.json"))) return mainStore
  }
  return DEFAULT_STORE_DIR
}

export type TargetId = "disp" | "wasm-0" | "spacetime"
export type ViewTier = 1 | 2
export type ObjectiveId =
  | "x86-latency"
  | "wasm-compact"
  | "wasm-ops"
  | "disp-steps"
  | "spacetime-heat"
  | "spacetime-wires"
  | "spacetime-steps"

export interface ViewMetrics {
  dispSteps?: number
  wasmOps?: number
  wasmBytes?: number
  jitNs?: number
  /// Hardware-calibrated predicted latency (ns) from fitted op/alloc/callback weights
  calibratedNs?: number
  /// Measured asymptotic scaling across multi-size inputs
  scalingOrder?: "O(1)" | "O(log n)" | "O(n)" | "O(n log n)" | "O(n^2)" | "O(2^n)"
  /// Observed latency slope (ns per unit input size) from multi-size probes
  nsPerUnit?: number
  instrCount?: number
  cacheMisses?: number
  spacetimeSteps?: number
  spacetimeCopies?: number
  spacetimeWireHops?: number
  spacetimeHeatFJ?: number
  spacetimePeakNodes?: number
}

export interface ProofReceipt {
  kind: CertKind
  /// Disp proof term or theorem source (zero-trust re-verifiable from scratch)
  dispProof?: string
  /// Named certificate (e.g. in `lib/wasm/proofs.disp`)
  certName?: string
  /// Certified rewrite rules used during e-graph/lowering derivation
  rulesUsed?: string[]
  /// Kernel source digest under which this proof was last verified
  verifiedByKernelHash?: string
  /// Unified `T_0`-rooted provenance record (`src/core/provenance.ts`)
  provenance?: ProvenanceRecord
}

/// Resolve a stored view's unified `ProvenanceRecord` (even for older views without `proof.provenance`).
export function viewProvenance(v: StoredView, expectedKernelHash?: string): ProvenanceRecord {
  if (expectedKernelHash != null) {
    return provenanceFromCertKind(v.proof.kind, v.viewHash, v.proof.verifiedByKernelHash, expectedKernelHash)
  }
  if (v.proof.provenance) return v.proof.provenance
  const tier = trustTierOfCertKind(v.proof.kind, true)
  const kh = v.proof.verifiedByKernelHash
  return isKernelTrusted(tier) && kh
    ? { tier, certChain: [kh, v.viewHash], rootLockHash: kh }
    : { tier, certChain: [] }
}

export interface RepresentationInfo {
  /// Source (Tier-0) Disp type name, e.g. `"Nat"` or `"List(Nat)"`
  fromType: string
  /// Target (Tier-1/2) representation type name, e.g. `"BinNat"`, `"DiffList(Nat)"`, `"U64"`
  toType: string
  /// Named `Equiv` or guarded-codec witness justifying the swap
  equivName: string
  /// Optional Merkle SHA-256 of the `Equiv` tree handle (enables cross-view boundary fusion checks)
  equivHash?: string
  /// Whether intermediate `to`/`from` conversions were fused away
  fused?: boolean
  /// True when the representation is bounded (e.g. `U64`) and traps on overflow to fall back to Tier 0
  guardedOverflow?: boolean
}

export interface StoredView<TCode = unknown> {
  schemaVersion: 1
  viewHash: string
  specName: string
  specHash: string
  tier: ViewTier
  target: TargetId
  arity: number
  /// Tier 1: Disp/ternary source; Tier 2: target IR AST or serialized code
  code: TCode
  proof: ProofReceipt
  metrics: ViewMetrics
  /// Optional cubical/observational representation swap metadata (`Equiv(A, B)` or guarded `U64`)
  representation?: RepresentationInfo
  /// Optional pre-emitted target binary (e.g. `.wasm` bytes, base64-encoded)
  wasmBytesB64?: string
  createdAt: string
}

export interface StoreIndexEntry {
  specName: string
  views: string[]
}

export interface RefinementIndex {
  schemaVersion: 1
  kernelHash: string
  rulesHash?: string
  entries: Record<string, StoreIndexEntry>
}

export type ObjectiveFn = (view: StoredView) => number | null

export interface QueryOpts {
  target?: TargetId
  tier?: ViewTier
  /// When true, ignore `"bounded-exhaustive"` views (enforces `--strict-kernel` discipline)
  strictKernel?: boolean
  /// When set, ignore views whose `proof.verifiedByKernelHash` does not match this kernel digest
  requireKernelHash?: string
  /// When set, match only views produced via this representation equivalence name
  equivName?: string
}

export interface StoreInstallReport {
  hits: { name: string; specHash: string; viewHash: string; target: TargetId; score: number; certKind: CertKind }[]
  misses: string[]
  skippedStrict: string[]
  staleKernel: string[]
}

// ---- BigInt-safe canonical JSON

const jsonReplacer = (_k: string, v: unknown) =>
  typeof v === "bigint" ? { __bigint: v.toString() } : v

const jsonReviver = (_k: string, v: unknown) => {
  if (v && typeof v === "object" && "__bigint" in v && typeof (v as { __bigint: unknown }).__bigint === "string") {
    return BigInt((v as { __bigint: string }).__bigint)
  }
  return v
}

export function canonicalJson(x: unknown): string {
  return JSON.stringify(x, jsonReplacer)
}

export function parseCanonicalJson<T>(text: string): T {
  return JSON.parse(text, jsonReviver) as T
}

function sha256(data: string | Uint8Array): string {
  return createHash("sha256").update(data).digest("hex")
}

// ---- Content hashing (DAG-memoized Merkle tree hash + kernel digest)

/// Compute a deterministic, session-independent SHA-256 Merkle hash of any Disp tree handle.
/// Memoizes on session handles (numbers or interned `Tree` objects) so shared DAGs run in O(unique nodes).
export function hashTreeHandle<H>(
  session: Pick<Session<H>, "classify">,
  handle: H,
  memo: Map<H, string> = new Map(),
): string {
  if (!session.classify) throw new Error("hashTreeHandle: session does not implement classify")
  const stack: [H, boolean][] = [[handle, false]]
  while (stack.length > 0) {
    const [h, expanded] = stack.pop()!
    if (memo.has(h)) continue
    const c = session.classify(h)
    if (c.tag === "leaf") {
      memo.set(h, sha256("L"))
    } else if (c.tag === "stem") {
      if (!expanded) {
        stack.push([h, true], [c.child, false])
      } else {
        memo.set(h, sha256(`S:${memo.get(c.child)!}`))
      }
    } else {
      if (!expanded) {
        stack.push([h, true], [c.right, false], [c.left, false])
      } else {
        memo.set(h, sha256(`F:${memo.get(c.left)!}:${memo.get(c.right)!}`))
      }
    }
  }
  return memo.get(handle)!
}

/// Content hash of a view's target + code (deduplicates identical realizations).
export function hashViewCode(target: TargetId, code: unknown): string {
  return sha256(`${target}:${canonicalJson(code)}`).slice(0, 24)
}

/// Stable digest of the Disp verified core sources (`core/primitives.disp`, `core/eff.disp`, `core/sym_machine.disp`, `core/kernel.disp`).
export function computeKernelHash(repoRoot: string = REPO): string {
  const files = [
    join(repoRoot, "core", "primitives.disp"),
    join(repoRoot, "core", "eff.disp"),
    join(repoRoot, "core", "sym_machine.disp"),
    join(repoRoot, "core", "kernel.disp"),
  ]
  const hash = createHash("sha256")
  for (const f of files) {
    if (!existsSync(f)) continue
    hash.update(f).update("\0").update(readFileSync(f))
  }
  return hash.digest("hex").slice(0, 24)
}

/// Built-in objective functions mapping a `StoredView` to a finite cost (`null` = inapplicable / +∞).
export function objectiveScorer(obj: ObjectiveId | ObjectiveFn): ObjectiveFn {
  if (typeof obj === "function") return obj
  switch (obj) {
    case "x86-latency":
      return v => (v.metrics.jitNs !== undefined ? v.metrics.jitNs : v.metrics.calibratedNs ?? v.metrics.wasmOps ?? null)
    case "wasm-compact":
      return v => (v.metrics.wasmBytes !== undefined ? v.metrics.wasmBytes : v.metrics.instrCount ?? null)
    case "wasm-ops":
      return v => v.metrics.wasmOps ?? null
    case "disp-steps":
      return v => v.metrics.dispSteps ?? null
    case "spacetime-heat":
      return v => v.metrics.spacetimeHeatFJ ?? null
    case "spacetime-wires":
      return v => v.metrics.spacetimeWireHops ?? null
    case "spacetime-steps":
      return v => v.metrics.spacetimeSteps ?? null
  }
}

/// Check whether `a` Pareto-dominates `b` across latency, code size, Disp steps, and Spacetime physical axes.
function dominates(a: ViewMetrics, b: ViewMetrics): boolean {
  const keys: (keyof ViewMetrics)[] = [
    "jitNs", "wasmBytes", "wasmOps", "dispSteps",
    "spacetimeHeatFJ", "spacetimeWireHops", "spacetimeSteps",
  ]
  let compared = 0
  let strictlyBetter = false
  for (const k of keys) {
    const va = a[k], vb = b[k]
    if (va === undefined && vb === undefined) continue
    if (va === undefined || vb === undefined) return false // incomparable axis
    compared++
    if (va > vb) return false
    if (va < vb) strictlyBetter = true
  }
  return compared > 0 && strictlyBetter
}

/// Measure a Disp function handle on the memo-free, spatially-priced Spacetime Wiring backend
/// across one or more argument tuples (transferred via canonical ternary text).
export function measureOnSpacetime<H>(
  session: Pick<Session<H>, "dumpTernary">,
  fnHandle: H,
  argTuples: readonly (readonly H[])[],
): {
  results: string[]
  metrics: Pick<ViewMetrics, "spacetimeSteps" | "spacetimeCopies" | "spacetimeWireHops" | "spacetimeHeatFJ" | "spacetimePeakNodes">
} {
  const fnTernary = session.dumpTernary(fnHandle)
  const sp = spacetimeBackend.createSession()
  try {
    const results: string[] = []
    for (const args of argTuples) {
      let cur = sp.loadTernary(fnTernary)
      for (const a of args) {
        cur = sp.apply(cur, sp.loadTernary(session.dumpTernary(a)))
      }
      results.push(sp.dumpTernary(cur))
    }
    const st = sp.stats!()
    return {
      results,
      metrics: {
        spacetimeSteps: st.steps,
        spacetimeCopies: st.copies ?? 0,
        spacetimeWireHops: st.wireHops ?? 0,
        spacetimeHeatFJ: st.heatFJ ?? 0,
        spacetimePeakNodes: st.peakNodes ?? 0,
      },
    }
  } finally {
    sp.dispose()
  }
}

/// Measure a Disp realization on Spacetime Wiring and record it in a `RefinementStore`
/// under `specHandle`'s Merkle SHA-256 (co-located with any other target views for the same spec).
export function recordSpacetimeView<H>(
  store: RefinementStore,
  session: Pick<Session<H>, "classify" | "dumpTernary">,
  opts: {
    specName: string
    specHandle: H
    implHandle: H
    arity: number
    argTuples: readonly (readonly H[])[]
    proof: ProofReceipt
    representation?: RepresentationInfo
    codeLabel?: string
  },
): { view: StoredView<string>; results: string[] } {
  const specHash = hashTreeHandle(session, opts.specHandle)
  const { results, metrics } = measureOnSpacetime(session, opts.implHandle, opts.argTuples)
  const code = opts.codeLabel ?? session.dumpTernary(opts.implHandle)
  const view = store.put({
    specName: opts.specName,
    specHash,
    tier: 1,
    target: "spacetime",
    arity: opts.arity,
    code,
    proof: {
      ...opts.proof,
      verifiedByKernelHash: opts.proof.verifiedByKernelHash ?? store.kernelHash,
    },
    metrics,
    ...(opts.representation ? { representation: opts.representation } : {}),
  }) as StoredView<string>
  return { view, results }
}

/// Record a Tier-1 pure-Disp realization (e.g. a cubical `Equiv` representation swap) in `RefinementStore`
/// under `specHandle`'s Merkle SHA-256, co-located with any Spacetime or Wasm views for the same spec.
export function recordDispView<H>(
  store: RefinementStore,
  session: Pick<Session<H>, "classify" | "dumpTernary">,
  opts: {
    specName: string
    specHandle: H
    implHandle: H
    arity: number
    proof: ProofReceipt
    metrics: ViewMetrics
    representation?: RepresentationInfo
    codeLabel?: string
  },
): StoredView<string> {
  const specHash = hashTreeHandle(session, opts.specHandle)
  const code = opts.codeLabel ?? session.dumpTernary(opts.implHandle)
  return store.put({
    specName: opts.specName,
    specHash,
    tier: 1,
    target: "disp",
    arity: opts.arity,
    code,
    proof: {
      ...opts.proof,
      verifiedByKernelHash: opts.proof.verifiedByKernelHash ?? store.kernelHash,
    },
    metrics: opts.metrics,
    ...(opts.representation ? { representation: opts.representation } : {}),
  }) as StoredView<string>
}

// ---- RefinementStore

export class RefinementStore {
  readonly dir: string
  readonly objectsDir: string
  readonly indexPath: string
  #index: RefinementIndex

  constructor(dir: string = DEFAULT_STORE_DIR, kernelHash: string = computeKernelHash()) {
    this.dir = resolve(dir)
    this.objectsDir = join(this.dir, "objects")
    this.indexPath = join(this.dir, "index.json")
    this.#index = this.#loadIndex(kernelHash)
  }

  get kernelHash(): string { return this.#index.kernelHash }

  #loadIndex(defaultKernelHash: string): RefinementIndex {
    if (existsSync(this.indexPath)) {
      return parseCanonicalJson<RefinementIndex>(readFileSync(this.indexPath, "utf-8"))
    }
    return { schemaVersion: 1, kernelHash: defaultKernelHash, entries: {} }
  }

  #saveIndex(): void {
    mkdirSync(this.objectsDir, { recursive: true })
    writeFileSync(this.indexPath, JSON.stringify(this.#index, null, 2) + "\n")
  }

  #objPath(viewHash: string): string {
    return join(this.objectsDir, `${viewHash}.json`)
  }

  /// Store a verified view under its content hash `(specHash, viewHash)` without overwriting
  /// incomparable Pareto peers (e.g. keeps both a fast x86 view and a compact `.wasm` view).
  put<TCode = unknown>(
    input: Omit<StoredView<TCode>, "schemaVersion" | "viewHash" | "createdAt"> & { viewHash?: string; createdAt?: string },
  ): StoredView<TCode> {
    const viewHash = input.viewHash ?? hashViewCode(input.target, input.code)
    const view: StoredView<TCode> = {
      schemaVersion: 1,
      viewHash,
      specName: input.specName,
      specHash: input.specHash,
      tier: input.tier,
      target: input.target,
      arity: input.arity,
      code: input.code,
      proof: {
        ...input.proof,
        provenance: input.proof.provenance ?? (
          input.proof.verifiedByKernelHash
            ? provenanceFromCertKind(input.proof.kind, viewHash, input.proof.verifiedByKernelHash)
            : { tier: trustTierOfCertKind(input.proof.kind, true), certChain: [] }
        ),
      },
      metrics: { ...input.metrics },
      ...(input.representation ? { representation: { ...input.representation } } : {}),
      ...(input.wasmBytesB64 ? { wasmBytesB64: input.wasmBytesB64 } : {}),
      createdAt: input.createdAt ?? new Date().toISOString(),
    }
    mkdirSync(this.objectsDir, { recursive: true })
    writeFileSync(this.#objPath(viewHash), JSON.stringify(view, jsonReplacer, 2) + "\n")

    const entry = this.#index.entries[view.specHash] ?? { specName: view.specName, views: [] }
    entry.specName = view.specName
    if (!entry.views.includes(viewHash)) entry.views.push(viewHash)
    this.#index.entries[view.specHash] = entry
    this.#saveIndex()
    return view
  }

  /// Read one stored view object by its `viewHash`.
  getObject<TCode = unknown>(viewHash: string): StoredView<TCode> | null {
    const p = this.#objPath(viewHash)
    if (!existsSync(p)) return null
    return parseCanonicalJson<StoredView<TCode>>(readFileSync(p, "utf-8"))
  }

  /// Return all stored views for `specHash`.
  viewsFor(specHash: string, opts: QueryOpts = {}): StoredView[] {
    const entry = this.#index.entries[specHash]
    if (!entry) return []
    const out: StoredView[] = []
    for (const vh of entry.views) {
      const v = this.getObject(vh)
      if (!v) continue
      if (opts.target && v.target !== opts.target) continue
      if (opts.tier && v.tier !== opts.tier) continue
      if (opts.strictKernel && !isKernelTrusted(viewProvenance(v, opts.requireKernelHash).tier)) continue
      if (opts.requireKernelHash && v.proof.verifiedByKernelHash !== opts.requireKernelHash) continue
      if (opts.equivName && v.representation?.equivName !== opts.equivName) continue
      out.push(v)
    }
    return out
  }

  /// Select the lowest-cost view for `specHash` under `objective` (`null` if none qualifies).
  bestFor(
    specHash: string,
    objective: ObjectiveId | ObjectiveFn,
    opts: QueryOpts = {},
  ): { view: StoredView; score: number } | null {
    const scoreFn = objectiveScorer(objective)
    let best: { view: StoredView; score: number } | null = null
    for (const v of this.viewsFor(specHash, opts)) {
      const s = scoreFn(v)
      if (s === null || !Number.isFinite(s)) continue
      if (!best || s < best.score) best = { view: v, score: s }
    }
    return best
  }

  /// Pareto frontier of views for `specHash` (drops strictly dominated peers of the same target & cert kind).
  paretoFrontier(specHash: string, opts: QueryOpts = {}): StoredView[] {
    const vs = this.viewsFor(specHash, opts)
    return vs.filter(cand =>
      !vs.some(other =>
        other.viewHash !== cand.viewHash
        && other.target === cand.target
        && other.proof.kind === cand.proof.kind
        && dominates(other.metrics, cand.metrics),
      ),
    )
  }

  /// Drop strictly dominated views from disk for `specHash` (compact storage without losing any objective winner).
  pruneDominated(specHash: string): number {
    const entry = this.#index.entries[specHash]
    if (!entry) return 0
    const keep = new Set(this.paretoFrontier(specHash).map(v => v.viewHash))
    let removed = 0
    const keptHashes: string[] = []
    for (const vh of entry.views) {
      if (keep.has(vh)) {
        keptHashes.push(vh)
      } else {
        const p = this.#objPath(vh)
        if (existsSync(p)) unlinkSync(p)
        removed++
      }
    }
    entry.views = keptHashes
    this.#saveIndex()
    return removed
  }

  /// Clear cached check stamps (`verifiedByKernelHash`) and optional binary blobs — forces zero-trust re-verification.
  clearCheckCache(): number {
    let touched = 0
    for (const entry of Object.values(this.#index.entries)) {
      for (const vh of entry.views) {
        const v = this.getObject(vh)
        if (!v) continue
        delete v.proof.verifiedByKernelHash
        delete v.wasmBytesB64
        writeFileSync(this.#objPath(vh), JSON.stringify(v, jsonReplacer, 2) + "\n")
        touched++
      }
    }
    return touched
  }

  /// Stamp a view as verified under `kernelHash` (after running a real verifier).
  markVerified(viewHash: string, kernelHash: string, wasmBytes?: Uint8Array | null): StoredView | null {
    const v = this.getObject(viewHash)
    if (!v) return null
    v.proof.verifiedByKernelHash = kernelHash
    if (wasmBytes) {
      v.wasmBytesB64 = Buffer.from(wasmBytes).toString("base64")
      v.metrics.wasmBytes = wasmBytes.length
    }
    writeFileSync(this.#objPath(viewHash), JSON.stringify(v, jsonReplacer, 2) + "\n")
    this.#index.kernelHash = kernelHash
    this.#saveIndex()
    return v
  }

  /// Match `(name, handle)` bindings against stored views for `objective` and invoke `install`
  /// for each qualifying winner (backend-agnostic; enforces `strictKernel` and `requireKernelHash`).
  installForBindings<H>(
    session: Pick<Session<H>, "classify">,
    bindings: readonly { name: string; handle: H }[],
    objective: ObjectiveId | ObjectiveFn,
    install: (handle: H, view: StoredView) => boolean,
    opts: QueryOpts = {},
  ): StoreInstallReport {
    const memo = new Map<H, string>()
    const report: StoreInstallReport = { hits: [], misses: [], skippedStrict: [], staleKernel: [] }

    for (const { name, handle } of bindings) {
      const specHash = hashTreeHandle(session, handle, memo)
      const allForTarget = this.viewsFor(specHash, { target: opts.target, tier: opts.tier })
      if (allForTarget.length === 0) {
        report.misses.push(name)
        continue
      }
      const best = this.bestFor(specHash, objective, opts)
      if (!best) {
        if (opts.strictKernel && !allForTarget.some(v => v.proof.kind === "kernel-certified")) {
          report.skippedStrict.push(name)
        } else {
          report.staleKernel.push(name)
        }
        continue
      }
      const { view, score } = best
      if (install(handle, view)) {
        report.hits.push({
          name,
          specHash,
          viewHash: view.viewHash,
          target: view.target,
          score,
          certKind: view.proof.kind,
        })
      } else {
        report.skippedStrict.push(name)
      }
    }
    return report
  }

  stats(): { specs: number; objects: number; kernelHash: string } {
    const specs = Object.keys(this.#index.entries).length
    const objects = Object.values(this.#index.entries).reduce((n, e) => n + e.views.length, 0)
    return { specs, objects, kernelHash: this.#index.kernelHash }
  }
}
