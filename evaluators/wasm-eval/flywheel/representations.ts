// Cubical / observational representation registry & flywheel `RepSwapWorker`:
//   1. `List(A) <-> DiffList(A)` (`lib/search/repr_difflist.disp` — O(n^2) -> O(n) via Cayley `Equiv`)
//   2. `Nat <-> BinNat` (`lib/search/repr_binnat.disp` — O(1) dbl, O(log n) add/mul/le via canonical binary `Equiv`)
//   3. Guarded `Nat <-> U64` (`wrapU64AsNatWTFunc` — decodes unary `Nat` to native 64-bit `i64` words in
//      Wasm-0/1 `WTFunc`, runs native hardware ops with overflow `Trap`, and falls back to Tier-0 Disp on
//      any off-domain tree or `>= 2^64` overflow).
//
// Integrates directly with `workers.ts` (`Worker` / `runCascade`), `apply.ts` (`recordWinnerToStore`),
// and `src/opt/store.ts` (`RefinementStore` + `RepresentationInfo`), keying every representation-changed
// Tier-1 / Tier-2 view under the original Tier-0 spec's Merkle SHA-256 `specHash`.

import { mkdirSync, writeFileSync } from "node:fs"
import { dirname, join, relative } from "node:path"
import { fileURLToPath } from "node:url"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import type { ProofReceipt, RefinementStore, RepresentationInfo, StoredView, ViewMetrics } from "../../../src/opt/store.js"
import { recordWinnerToStore } from "./apply.js"
import { W, instrCount, treeBuilder, type WFunc, type WInstr } from "./ast.js"
import { evalTower } from "./score.js"
import { polishWithEgg, type Worker, type WorkerContext, type WorkerOutcome } from "./workers.js"

const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")

// ---- 1. Representation Registry

export interface RepresentationEntry {
  readonly id: string
  readonly fromType: string
  readonly toType: string
  readonly equivName: string
  /// Disp module containing the kernel-checked `Equiv` (when pure-Disp backed)
  readonly dispModule?: string
  /// True when target is bounded (e.g. `U64`) and uses `Trap` fallback to Tier-0 on overflow
  readonly guardedOverflow: boolean
  readonly summary: string
}

export const REPRESENTATIONS: readonly RepresentationEntry[] = [
  {
    id: "list-difflist",
    fromType: "List(A)",
    toType: "DiffList(A)",
    equivName: "list_dl_equiv",
    dispModule: "lib/search/repr_difflist.disp",
    guardedOverflow: false,
    summary: "Cayley difference-list equivalence: O(1) concat turns O(n^2) left-nested rev/flatten into O(n)",
  },
  {
    id: "nat-binnat",
    fromType: "Nat",
    toType: "BinNat",
    equivName: "nat_bin_equiv",
    dispModule: "lib/search/repr_binnat.disp",
    guardedOverflow: false,
    summary: "Canonical positive binary naturals: O(1) dbl, O(log n) add/le, O(log a * log b) mul",
  },
  {
    id: "nat-u64-guarded",
    fromType: "Nat",
    toType: "U64",
    equivName: "nat_u64_guarded",
    guardedOverflow: true,
    summary: "Domain-guarded native 64-bit word representation in Wasm-0/1; traps on off-domain or >= 2^64 overflow to fall back to Tier 0",
  },
]

export function findRepresentation(id: string): RepresentationEntry | undefined {
  return REPRESENTATIONS.find(r => r.id === id)
}

export function representationInfoFor(
  entry: RepresentationEntry,
  opts: { equivHash?: string; fused?: boolean } = {},
): RepresentationInfo {
  return {
    fromType: entry.fromType,
    toType: entry.toType,
    equivName: entry.equivName,
    ...(opts.equivHash ? { equivHash: opts.equivHash } : {}),
    ...(opts.fused ? { fused: true } : {}),
    ...(entry.guardedOverflow ? { guardedOverflow: true } : {}),
  }
}

// ---- 2. Guarded `Nat <-> U64` Wasm-0/1 `WTFunc` Synthesizer

export type NatRetEncoding = "nat" | "bool" | "arg0-or-arg1"

/// Emit a domain-guarded unary `Nat -> u64` decoder:
/// peels `treeIdx` using scratch tree local `curIdx` into word local `wordIdx`.
/// Traps on any stem, any fork with non-leaf left child, or `u64` overflow (`>= 2^64`).
function emitNatDecode(treeIdx: number, curIdx: number, wordIdx: number): WInstr[] {
  return [
    W.lget(treeIdx), W.lset(curIdx),
    W.const(0), W.lset(wordIdx),
    W.block([W.loop([
      W.lget(curIdx), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
      W.lget(curIdx), W.ttag, W.const(2), W.bin("Eq"), W.if([], [W.trap]),
      W.lget(curIdx), W.tchild0, W.ttag, W.if([W.trap], []),
      W.lget(wordIdx), W.const(1), W.bin("Add"), W.ltee(wordIdx),
      W.const(0), W.bin("Eq"), W.if([W.trap], []),
      W.lget(curIdx), W.tchild1, W.lset(curIdx),
      W.br(0),
    ])]),
  ]
}

/// Emit a `u64 -> Disp tree` epilogue from word local `resWordIdx`:
///   - `"bool"`: `O(1)` (`1 -> leaf (true)`, `0 -> stem(leaf) (false)`)
///   - `"arg0-or-arg1"`: `O(1)` zero-allocation return of original tree `local 0` (if nonzero) or `local 1`
///   - `"nat"`: builds unary `Nat` tree of height `resWordIdx` into tree local `outTreeIdx`
function emitNatEncode(retKind: NatRetEncoding, resWordIdx: number, outTreeIdx: number): WInstr[] {
  if (retKind === "bool") {
    return [W.lget(resWordIdx), W.if([W.tleaf], [W.tleaf, W.tmkstem])]
  }
  if (retKind === "arg0-or-arg1") {
    return [W.lget(resWordIdx), W.if([W.lget(0)], [W.lget(1)])]
  }
  return [
    W.tleaf, W.lset(outTreeIdx),
    W.block([W.loop([
      W.lget(resWordIdx), W.const(0), W.bin("Eq"), W.brIf(1),
      W.tleaf, W.lget(outTreeIdx), W.tmkfork, W.lset(outTreeIdx),
      W.lget(resWordIdx), W.const(1), W.bin("Sub"), W.lset(resWordIdx),
      W.br(0),
    ])]),
    W.lget(outTreeIdx),
  ]
}

/// Wrap a native 64-bit word computation (`coreBody`) into a domain-guarded, overflow-safe `WTFunc`
/// operating on unary Disp `Nat` trees.
///
/// Local layout (strictly separated tree vs word slots for static Wasm-0/1 slot typing):
///   - `0 .. arity-1`         : input `Nat` trees (kept intact for `"arg0-or-arg1"`)
///   - `arity`                : scratch tree cursor / output tree builder
///   - `arity + 1 .. 2*arity` : decoded `u64` word arguments `[w0, ...]`
///   - `2*arity + 1`          : result `u64` word (`resWord`)
///   - `2*arity + 2 ..`       : optional `extraWordLocals` (all pre-initialized to `0`)
export function wrapU64AsNatWTFunc(opts: {
  arity: 1 | 2
  retKind: NatRetEncoding
  extraWordLocals?: number
  buildCore: (locals: { w0: number; w1: number; res: number; extra: number[] }) => WInstr[]
}): WFunc {
  const { arity, retKind } = opts
  const extraCount = opts.extraWordLocals ?? 0
  const curTree = arity
  const w0 = arity + 1
  const w1 = arity === 2 ? arity + 2 : w0
  const resWord = arity + 1 + arity
  const extra: number[] = []
  for (let i = 0; i < extraCount; i++) extra.push(resWord + 1 + i)

  const numLocals = 1 + arity + 1 + extraCount // curTree + w_i + resWord + extra
  const body: WInstr[] = [
    // Initialize all word locals before any loop so static slot types stay unified
    W.const(0), W.lset(resWord),
    ...extra.flatMap(idx => [W.const(0), W.lset(idx)]),
    ...emitNatDecode(0, curTree, w0),
    ...(arity === 2 ? emitNatDecode(1, curTree, w1) : []),
    ...opts.buildCore({ w0, w1, res: resWord, extra }),
    ...emitNatEncode(retKind, resWord, curTree),
  ]
  return W.tfunc(arity, numLocals, 0, body)
}

export interface ReprCandidate {
  readonly label: string
  readonly repr: RepresentationEntry
  readonly fn: WFunc
  readonly summary: string
}

/// Library of guarded `Nat <-> U64` Wasm-0/1 candidates keyed by arity and return kind.
/// Each candidate traps on `u64` overflow so `wasm-eval` automatically falls back to Tier 0.
export function u64BackedNatCandidates(opts: {
  arity: number
  retType?: string
  hintName?: string
}): ReprCandidate[] {
  const repr = findRepresentation("nat-u64-guarded")!
  const out: ReprCandidate[] = []

  if (opts.arity === 1) {
    const wantsNat = !opts.retType || opts.retType === "Nat"
    const wantsBool = !opts.retType || opts.retType === "Bool"

    if (wantsNat) {
      // Nat.dbl: a + a, trapping on overflow (sum < a)
      out.push({
        label: "u64:dbl",
        repr,
        summary: "Nat <-> U64 guarded doubling (a + a with overflow trap)",
        fn: wrapU64AsNatWTFunc({
          arity: 1,
          retKind: "nat",
          buildCore: ({ w0, res }) => [
            W.lget(w0), W.lget(w0), W.bin("Add"), W.ltee(res),
            W.lget(w0), W.bin("LtU"), W.if([W.trap], []),
          ],
        }),
      })
      // Nat.halve: a >> 1 (never overflows)
      out.push({
        label: "u64:halve",
        repr,
        summary: "Nat <-> U64 native bit-shift halving (a >> 1)",
        fn: wrapU64AsNatWTFunc({
          arity: 1,
          retKind: "nat",
          buildCore: ({ w0, res }) => [W.lget(w0), W.const(1), W.bin("ShrU"), W.lset(res)],
        }),
      })
      // Nat.log2: floor(log2(n)) for n >= 1, 0 for n = 0 (at most 63 shifts, never overflows)
      out.push({
        label: "u64:log2",
        repr,
        summary: "Nat <-> U64 native bit-shift log2 (O(log n) shifts instead of O(n) repeated halve)",
        fn: wrapU64AsNatWTFunc({
          arity: 1,
          retKind: "nat",
          buildCore: ({ w0, res }) => [
            W.block([W.loop([
              W.lget(w0), W.const(2), W.bin("LtU"), W.brIf(1),
              W.lget(w0), W.const(1), W.bin("ShrU"), W.lset(w0),
              W.lget(res), W.const(1), W.bin("Add"), W.lset(res),
              W.br(0),
            ])]),
          ],
        }),
      })
    }

    if (wantsBool) {
      out.push({
        label: "u64:is_zero",
        repr,
        summary: "Nat <-> U64 is_zero",
        fn: wrapU64AsNatWTFunc({
          arity: 1,
          retKind: "bool",
          buildCore: ({ w0, res }) => [W.lget(w0), W.const(0), W.bin("Eq"), W.lset(res)],
        }),
      })
    }
  } else if (opts.arity === 2) {
    const wantsBool = !opts.retType || opts.retType === "Bool"
    const wantsNat = !opts.retType || opts.retType === "Nat"

    if (wantsBool) {
      out.push({
        label: "u64:le",
        repr,
        summary: "Nat <-> U64 native i64.le_u with O(1) Bool encode",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "bool",
          buildCore: ({ w0, w1, res }) => [W.lget(w0), W.lget(w1), W.bin("LeU"), W.lset(res)],
        }),
      })
      out.push({
        label: "u64:lt",
        repr,
        summary: "Nat <-> U64 native i64.lt_u with O(1) Bool encode",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "bool",
          buildCore: ({ w0, w1, res }) => [W.lget(w0), W.lget(w1), W.bin("LtU"), W.lset(res)],
        }),
      })
    }

    if (wantsNat) {
      // Nat.min: O(1) zero-allocation return of winning original Nat tree
      out.push({
        label: "u64:min",
        repr,
        summary: "Nat <-> U64 native i64.le_u returning original Nat tree in O(1)",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "arg0-or-arg1",
          buildCore: ({ w0, w1, res }) => [W.lget(w0), W.lget(w1), W.bin("LeU"), W.lset(res)],
        }),
      })
      // Nat.max: O(1) zero-allocation return of winning original Nat tree
      out.push({
        label: "u64:max",
        repr,
        summary: "Nat <-> U64 native i64.le_u returning original Nat tree in O(1)",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "arg0-or-arg1",
          buildCore: ({ w0, w1, res }) => [W.lget(w1), W.lget(w0), W.bin("LeU"), W.lset(res)],
        }),
      })
      // Nat.dist: |a - b| (never overflows)
      out.push({
        label: "u64:dist",
        repr,
        summary: "Nat <-> U64 absolute difference |a - b|",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "nat",
          buildCore: ({ w0, w1, res }) => [
            W.lget(w0), W.lget(w1), W.bin("LtU"),
            W.if(
              [W.lget(w1), W.lget(w0), W.bin("Sub"), W.lset(res)],
              [W.lget(w0), W.lget(w1), W.bin("Sub"), W.lset(res)],
            ),
          ],
        }),
      })
      // Nat.saturating_sub: max(a - b, 0) (never overflows)
      out.push({
        label: "u64:sat_sub",
        repr,
        summary: "Nat <-> U64 saturating subtraction",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "nat",
          buildCore: ({ w0, w1, res }) => [
            W.lget(w0), W.lget(w1), W.bin("LtU"),
            W.if([W.const(0), W.lset(res)], [W.lget(w0), W.lget(w1), W.bin("Sub"), W.lset(res)]),
          ],
        }),
      })
      // Nat.add: a + b with overflow trap (sum < a)
      out.push({
        label: "u64:add",
        repr,
        summary: "Nat <-> U64 guarded addition (traps on >= 2^64 overflow)",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "nat",
          buildCore: ({ w0, w1, res }) => [
            W.lget(w0), W.lget(w1), W.bin("Add"), W.ltee(res),
            W.lget(w0), W.bin("LtU"), W.if([W.trap], []),
          ],
        }),
      })
      // Nat.mul: a * b with overflow trap (a != 0 && (a * b) / a != b)
      out.push({
        label: "u64:mul",
        repr,
        summary: "Nat <-> U64 guarded multiplication (O(1) i64.mul vs O(a*b) unary recursion; traps on overflow)",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "nat",
          buildCore: ({ w0, w1, res }) => [
            W.lget(w0), W.lget(w1), W.bin("Mul"), W.lset(res),
            W.lget(w0), W.if([
              W.lget(res), W.lget(w0), W.bin("DivU"), W.lget(w1), W.bin("Eq"),
              W.if([], [W.trap]),
            ], []),
          ],
        }),
      })
      // Nat.pow: binary exponentiation by squaring in u64 with overflow traps on every multiply
      out.push({
        label: "u64:pow",
        repr,
        summary: "Nat <-> U64 guarded binary exponentiation (O(log exp) i64.mul vs O(base^exp) unary recursion)",
        fn: wrapU64AsNatWTFunc({
          arity: 2,
          retKind: "nat",
          extraWordLocals: 1, // extra[0] = tmp product for overflow check
          buildCore: ({ w0, w1, res, extra }) => {
            const tmp = extra[0]
            return [
              W.const(1), W.lset(res),
              W.block([W.loop([
                W.lget(w1), W.const(0), W.bin("Eq"), W.brIf(1),
                // if (exp & 1) { res = checked_mul(res, base) }
                W.lget(w1), W.const(1), W.bin("And"), W.if([
                  W.lget(res), W.lget(w0), W.bin("Mul"), W.lset(tmp),
                  W.lget(w0), W.if([
                    W.lget(tmp), W.lget(w0), W.bin("DivU"), W.lget(res), W.bin("Eq"),
                    W.if([], [W.trap]),
                  ], []),
                  W.lget(tmp), W.lset(res),
                ], []),
                W.lget(w1), W.const(1), W.bin("ShrU"), W.lset(w1),
                // if (exp != 0) { base = checked_mul(base, base) }
                W.lget(w1), W.if([
                  W.lget(w0), W.lget(w0), W.bin("Mul"), W.lset(tmp),
                  W.lget(w0), W.if([
                    W.lget(tmp), W.lget(w0), W.bin("DivU"), W.lget(w0), W.bin("Eq"),
                    W.if([], [W.trap]),
                  ], []),
                  W.lget(tmp), W.lset(w0),
                ], []),
                W.br(0),
              ])]),
            ]
          },
        }),
      })
    }
  }

  // Prioritize any candidate whose suffix matches the target name (e.g. `Nat.mul` -> `u64:mul`)
  if (opts.hintName) {
    const tail = opts.hintName.split(".").pop()?.toLowerCase() ?? ""
    out.sort((a, b) => {
      const am = a.label.endsWith(`:${tail}`) ? 0 : 1
      const bm = b.label.endsWith(`:${tail}`) ? 0 : 1
      return am - bm
    })
  }
  return out
}

// ---- 3. Pluggable Flywheel `RepSwapWorker`

function parseSigTypes(typeSig?: string): { params: string[]; ret?: string } {
  if (!typeSig) return { params: [] }
  const parts = typeSig.split("->").map(s => s.trim())
  if (parts.length < 2) return { params: [] }
  const clean = (s: string) => {
    const m = s.match(/:\s*([A-Za-z0-9_() ]+)\}?$/)
    return (m ? m[1] : s).replace(/[{}()]/g, "").trim()
  }
  return {
    params: parts.slice(0, -1).map(clean),
    ret: clean(parts[parts.length - 1]),
  }
}

/// Untrusted flywheel worker that proposes representation-swapped Wasm-0/1 `WTFunc` candidates
/// (starting with guarded `Nat <-> U64` conversions for `Nat`-typed targets), polishes them via `egg`,
/// and submits them through the exact same `Tower` + `Archive` soundness pipeline.
export class RepSwapWorker implements Worker {
  readonly name = "rep-swap"

  async run(ctx: WorkerContext): Promise<WorkerOutcome> {
    const t0 = performance.now()
    if (!ctx.problem.isTree) {
      return { worker: this.name, attempts: 0, improved: false, ms: performance.now() - t0, tokens: 0, distilledRules: 0, rejectedRules: 0 }
    }
    const sig = parseSigTypes(ctx.problem.typeSig)
    const allNatParams = sig.params.length === ctx.problem.arity && sig.params.every(p => p === "Nat")
    const looksNatTarget = allNatParams || ctx.problem.name.startsWith("Nat.")
    if (!looksNatTarget || (ctx.problem.arity !== 1 && ctx.problem.arity !== 2)) {
      return { worker: this.name, attempts: 0, improved: false, ms: performance.now() - t0, tokens: 0, distilledRules: 0, rejectedRules: 0 }
    }

    const candidates = u64BackedNatCandidates({
      arity: ctx.problem.arity,
      retType: sig.ret === "Nat" || sig.ret === "Bool" ? sig.ret : undefined,
      hintName: ctx.problem.name,
    })

    let attempts = 0
    let improved = false
    for (let i = 0; i < candidates.length; i++) {
      const cand = candidates[i]
      attempts++
      const tCand = performance.now()
      const opsBefore = instrCount(cand.fn)
      let fn = cand.fn
      let progHandle = treeBuilder(ctx.session).func(cand.fn)
      let polishRules: string[] = []
      if (ctx.strategy.polishWithEgraph) {
        const pol = polishWithEgg(ctx, cand.fn)
        if (pol.changed) {
          fn = pol.fn
          progHandle = pol.progHandle
          polishRules = pol.rulesUsed
        }
      }
      const res = await evalTower(ctx.problem.tower, fn, ctx.archive.threshold())
      const candMs = performance.now() - tCand
      const didImprove = ctx.archive.record(this.name, i + 1, fn, progHandle, res, candMs, {
        opsBeforePolish: opsBefore,
        polishRules,
      })
      if (didImprove) {
        improved = true
        if (ctx.archive.satisfied(ctx.strategy.targetSpeedup)) break
      }
    }

    return {
      worker: this.name,
      attempts,
      improved,
      ms: performance.now() - t0,
      tokens: 0,
      distilledRules: 0,
      rejectedRules: 0,
    }
  }
}

// ---- 4. `RefinementStore` helper & `.opt.disp` Representation Overlay Emitter

/// Persist a Tier-2 representation-swapped Wasm view under its Tier-0 `specHash` with full `RepresentationInfo`.
export function recordReprWasmView(
  store: RefinementStore,
  session: WasmEvalSession,
  opts: {
    specName: string
    specHandle: number
    code: WFunc
    arity: number
    repr: RepresentationEntry
    proof: ProofReceipt
    metrics?: ViewMetrics
    equivHash?: string
    fused?: boolean
    cacheWasmBytes?: boolean
  },
): StoredView {
  const saved = recordWinnerToStore(store, session, {
    specName: opts.specName,
    specHandle: opts.specHandle,
    code: opts.code,
    arity: opts.arity,
    proof: opts.proof,
    metrics: opts.metrics,
    cacheWasmBytes: opts.cacheWasmBytes,
  })
  // Re-put with `representation` attached (same viewHash, idempotent index entry)
  return store.put({
    viewHash: saved.viewHash,
    specName: saved.specName,
    specHash: saved.specHash,
    tier: saved.tier,
    target: saved.target,
    arity: saved.arity,
    code: saved.code,
    proof: saved.proof,
    metrics: saved.metrics,
    representation: representationInfoFor(opts.repr, { equivHash: opts.equivHash, fused: opts.fused }),
    ...(saved.wasmBytesB64 ? { wasmBytesB64: saved.wasmBytesB64 } : {}),
  })
}

const relLib = (fromPath: string, libRel: string) => {
  const r = relative(dirname(fromPath), join(REPO, "lib", libRel))
  return r.startsWith(".") ? r : `./${r}`
}

/// Emit a checked `.opt.disp` representation-changing overlay wiring `iso_guard` / `iso_guard_2` / `path_guard`
/// to `lib/search/repr_difflist.disp` and `lib/search/repr_binnat.disp`.
export function emitReprOptDisp(outPath: string): string {
  const lines = [
    `// Generated by evaluators/wasm-eval/flywheel/representations.ts (emitReprOptDisp):`,
    `// Verified representation-changing overlay connecting Tier-0 specs to DiffList & BinNat via guards.`,
    `open use "${relLib(outPath, "kernel/prelude.disp")}"`,
    `open use raw "${relLib(outPath, "guards.disp")}"`,
    `open use "${relLib(outPath, "nat.disp")}"`,
    `open use "${relLib(outPath, "search/refine.disp")}"`,
    `open use "${relLib(outPath, "search/repr_difflist.disp")}"`,
    `open use "${relLib(outPath, "search/repr_binnat.disp")}"`,
    ``,
    `// Guarded specs rebound via verified representation swaps`,
    `guard(path_guard(List(List(Nat)) -> List(Nat))) flatten_fast : List(List(Nat)) -> List(Nat) := flatten_left_spec`,
    `flatten_fast := { new := flatten_difflist; proof := View.proof(view_flatten_difflist) }`,
    ``,
    `guard(iso_guard(Nat, BinNat, bin_equiv)) succ_fast := succ`,
    `succ_fast := { new := bin_succ; proof := pf_succ_iso }`,
    ``,
    `guard(iso_guard_2(Nat, BinNat, bin_equiv)) add_fast := Nat.add`,
    `add_fast := { new := bin_add; proof := pf_add_iso }`,
    ``,
    `guard(iso_guard_2(List(Nat), SnocList, snoc_equiv)) snoc_app_fast : List(Nat) -> List(Nat) -> List(Nat) := app_nat`,
    `snoc_app_fast := { new := snoc_append; proof := View.proof(view_append_snoc) }`,
    ``,
  ]
  const text = lines.join("\n")
  mkdirSync(dirname(outPath), { recursive: true })
  writeFileSync(outPath, text)
  return text
}
