// eager-jit Session backend — the hash-consed eager reducer plus a JIT that compiles hot
// function handles to native code, as an in-process Node N-API addon. Same Session shape as
// rust-eager-native (src/eval/rust-eager-native.ts): one `JitSession` napi object per
// Session owning its own arena, string interchange, unsigned u32 sentinels for exhausted /
// looped applies. Native only: JIT code needs executable pages, which wasm32 can't give.
// See evaluators/eager-jit/ARCHITECTURE.md.
//
// Compilation never changes a tree: classify/dumpTernary/equal see the same handle and the
// same structure whether or not it has been compiled (evaluators/eager-jit/REFLECTION_AND_OPT.md).
//
// The backend registers ONLY when evaluators/eager-jit/build-native.sh has produced the
// artifact, so `npm test` and the default loop never need a native toolchain.

import { createRequire } from "node:module"
import { existsSync } from "node:fs"
import { fileURLToPath } from "node:url"
import { dirname, join } from "node:path"
import type { Session, EvalBackend, SessionOpts, Budget, EvalStats, Classification } from "./types.js"

export const DEFAULT_ARTIFACT =
  join(dirname(fileURLToPath(import.meta.url)), "..", "..", "evaluators", "eager-jit", "artifacts", "eager_jit.node")
/// EAGER_JIT_ARTIFACT points at another build (A/B runs without a second checkout).
const ARTIFACT = process.env.EAGER_JIT_ARTIFACT || DEFAULT_ARTIFACT

export function eagerJitArtifactPath(): string { return ARTIFACT }
export function eagerJitAvailable(): boolean { return existsSync(ARTIFACT) }

// The napi class the addon exports (evaluators/eager-jit/crate). Same methods as
// rust-eager's EagerSession; napi-derive turns snake_case into camelCase.
interface JitSessionNative {
  leaf(): number
  stem(child: number): number
  fork(left: number, right: number): number
  apply(f: number, x: number, budget: number): number       // u32::MAX ⇒ exhausted, u32::MAX - 1 ⇒ loop
  applyLazy(f: number, x: number): number
  loadTernary(s: string): number
  dumpTernary(h: number, budget: number): string | null     // null ⇒ exhausted
  classify(h: number, budget: number): number               // 0=leaf 1=stem 2=fork, -1 exhausted
  child0(h: number): number
  child1(h: number): number
  equal(a: number, b: number, budget: number): number       // 0=false 1=true 2=exhausted
  interactions(): number
  counters?(): number[]
  nodeCount(): number
  freeCount(): number
  beginScope(): void
  endScope(keep: number[]): void
  recognizeTreeEq(handle: number): void
  recognizeMachine?(handle: number): void
  setMemoLimit(n: number): void
  recordCosts?(): void
  clearCaches(): void
  loadSnapshot(path: string, stamp: string): boolean
  saveSnapshot(path: string, stamp: string, minCost: number): number  // 1 saved, 0 unchanged, -1 error
  frozenHits(): number
  firstHits(): number
  hitCost(): number
  predictedColdAdd(): number
  profileLabel?(handle: number, centre: number, arity: number): void
  profileReport?(): number[]
  jitStats?(): number[]                                     // JIT counters; layout is the addon's
}
interface EagerJitAddon {
  JitSession: new () => JitSessionNative
}

const DEFAULT_BUDGET = 5_000_000_000
const EXHAUSTED = 0xffff_ffff
const LOOPED = 0xffff_fffe
const U32_MAX = 0xffff_ffff
const clampBudget = (n: number): number => (n > U32_MAX ? U32_MAX : n)
const MIN_BUDGET = 4_000_000_000

// One process-wide dylib, loaded lazily on the first session.
let addon: EagerJitAddon | undefined
function loadAddon(): EagerJitAddon {
  if (!addon) addon = createRequire(import.meta.url)(ARTIFACT) as EagerJitAddon
  return addon
}

class EagerJitSession implements Session<number> {
  readonly canonicalHandles = false
  #s: JitSessionNative
  #budget: number
  #noNativeIntercept: boolean

  constructor(opts?: SessionOpts) {
    this.#s = new (loadAddon().JitSession)()
    this.#budget = opts?.defaultBudget ?? DEFAULT_BUDGET
    this.#noNativeIntercept = opts?.noNativeIntercept === true
    const lim = Number(process.env.EAGER_JIT_MEMO_LIMIT ?? 0)
    if (Number.isFinite(lim) && lim > 0) this.#s.setMemoLimit(lim >>> 0)
  }

  clearCaches(): void { this.#s.clearCaches() }

  loadSnapshot(path: string, stamp: string): boolean { return this.#s.loadSnapshot(path, stamp) }
  saveSnapshot(path: string, stamp: string, minCost = 0): number { return this.#s.saveSnapshot(path, stamp, minCost) }
  recordCosts(): void { this.#s.recordCosts?.() }
  frozenHits(): number { return this.#s.frozenHits() }
  firstHits(): number { return this.#s.firstHits() }
  coldEquiv(): number { return this.#s.interactions() + this.#s.predictedColdAdd() }

  profileLabel(handle: number, centre: number, arity: number): void { this.#s.profileLabel?.(handle, centre, arity) }
  profileReport(): number[] { return this.#s.profileReport?.() ?? [] }
  /// Raw JIT counters from the addon ([] when the build has none).
  jitStats(): number[] { return this.#s.jitStats?.() ?? [] }

  leaf(): number { return this.#s.leaf() }
  stem(child: number): number { return this.#s.stem(child) }
  fork(left: number, right: number): number { return this.#s.fork(left, right) }

  #bud(budget?: Budget): number {
    return clampBudget(Math.max(budget?.remaining ?? this.#budget, MIN_BUDGET))
  }

  apply(f: number, x: number, budget?: Budget): number {
    const h = this.#s.apply(f, x, this.#bud(budget))
    if (h === EXHAUSTED) throw new Error("eager-jit: evaluation budget exhausted")
    if (h === LOOPED) throw new Error("eager-jit: loop detected: an application re-entered itself")
    return h
  }

  applyLazy(f: number, x: number): number { return this.#s.applyLazy(f, x) }

  loadTernary(s: string): number { return this.#s.loadTernary(s) }

  dumpTernary(h: number, budget?: Budget): string {
    const out = this.#s.dumpTernary(h, this.#bud(budget))
    if (out === null) throw new Error("eager-jit: evaluation budget exhausted (dump)")
    return out
  }

  equal(a: number, b: number, budget?: Budget): boolean {
    const r = this.#s.equal(a, b, this.#bud(budget))
    if (r > 1) throw new Error("eager-jit: evaluation budget exhausted (equal)")
    return r === 1
  }

  classify(h: number, budget?: Budget): Classification<number> {
    const tag = this.#s.classify(h, this.#bud(budget))
    if (tag === 0) return { tag: "leaf" }
    if (tag === 1) return { tag: "stem", child: this.#s.child0(h) }
    if (tag === 2) return { tag: "fork", left: this.#s.child0(h), right: this.#s.child1(h) }
    throw new Error("eager-jit: classify failed (budget exhausted?)")
  }

  stats(): EvalStats {
    const nodes = this.#s.nodeCount()
    const [calls, maxStack, leafRules, stemRules, kRules, sRules, triageLeafRules, triageStemRules,
      triageForkRules, treeEqRules, memoHits, memoMisses, memoWrites, cacheEntries] = this.#s.counters?.() ?? []
    return {
      steps: this.#s.interactions(), nodes, free: this.#s.freeCount(),
      frozenHits: this.#s.frozenHits(), firstHits: this.#s.firstHits(), hitCost: this.#s.hitCost(),
      ...(calls === undefined ? {} : {
        calls, maxStack, leafRules, stemRules, kRules, sRules, triageLeafRules, triageStemRules,
        triageForkRules, treeEqRules, memoHits, memoMisses, memoWrites, cacheEntries, uniqueNodes: nodes,
      }),
    }
  }

  // endScope also drops compiled code for freed handles, so a reused id never runs stale code.
  beginScope(): void { this.#s.beginScope() }
  endScope(keep: number[]): void { this.#s.endScope(keep) }

  recognizeNative(name: string, handle: number): void {
    if (this.#noNativeIntercept) return
    if (name === "tree_eq") this.#s.recognizeTreeEq(handle)
    else if (name === "m_advance") this.#s.recognizeMachine?.(handle)
  }

  dispose(): void { this.#s = undefined as unknown as JitSessionNative }
}

export const eagerJitBackend: EvalBackend<number> = {
  name: "eager-jit",
  natives(): ReadonlyMap<string, readonly string[]> { return new Map() },
  createSession(opts?: SessionOpts): EagerJitSession {
    if (!eagerJitAvailable())
      throw new Error(`eager-jit artifact missing: ${ARTIFACT} (run evaluators/eager-jit/build-native.sh)`)
    return new EagerJitSession(opts)
  },
}
