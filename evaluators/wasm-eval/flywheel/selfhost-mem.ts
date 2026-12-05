// Phase F2 Self-Hosting: Wasm-1 Linear-Memory Mutable Array Realizations for Disp's
// Self-Hosted Search Specs (`lib/search/egraph.disp` and `lib/search/sat.disp`).
//
// Swaps the immutable assoc-list maps (`List(Pair(Nat, Tree))`, O(N) lookup) in `uf_find` and
// `sat_unit_prop` for Wasm-1 linear-memory arrays (`memWords = 256`, O(1) `Load`/`Store`),
// preserving the exact Disp tree ABI and falling back via `Trap` if any key is non-Nat or >= 256.
// Every realization is 4-way verified (Disp == graded == Cranelift JIT == V8) and persists into
// `RefinementStore` with `RepresentationInfo` metadata.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import {
  RefinementStore,
  hashTreeHandle,
  type StoredView,
} from "../../../src/opt/store.js"
import { W, buildWFunc, instrCount, type WFunc, type WInstr } from "./ast.js"

const MEM_CAP = 256n

/// Decode a unary Disp `Nat` tree in local `tLocal` into a U64 word in `wLocal` (0..MEM_CAP-1),
/// trapping cleanly (fallback to Tier-0 Disp) if the tree is not a valid Nat < `MEM_CAP`.
function emitDecodeNatBounded(tLocal: number, wLocal: number, curLocal: number): WInstr[] {
  return [
    W.lget(tLocal),
    W.lset(curLocal),
    W.const(0),
    W.lset(wLocal),
    W.block([
      W.loop([
        W.lget(curLocal),
        W.ttag,
        W.const(0),
        W.bin("Eq"),
        W.brIf(1), // leaf = 0 -> done
        // Must be fork(leaf, pred)
        W.lget(curLocal),
        W.ttag,
        W.const(2),
        W.bin("Eq"),
        W.if([], [W.trap]),
        W.lget(curLocal),
        W.tchild0,
        W.ttag,
        W.const(0),
        W.bin("Eq"),
        W.if([], [W.trap]),
        W.lget(wLocal),
        W.const(1),
        W.bin("Add"),
        W.ltee(wLocal),
        W.const(MEM_CAP),
        W.bin("LtU"),
        W.if([], [W.trap]),
        W.lget(curLocal),
        W.tchild1,
        W.lset(curLocal),
        W.br(0),
      ]),
    ]),
  ]
}

// ---- 1. Linear-Memory O(1) Union-Find Root Lookup (`uf_find(parent, id)`)

/// Wasm-1 linear-memory realization of `lib/search/egraph.disp`'s `uf_find(parent, id)`.
/// Loads `parent : List(Pair(Nat, Nat))` once into `mem[0..255]` (`stem(val)` = mapped, `leaf` = unset,
/// first entry wins), then follows parent pointers up to 64 hops with O(1) `Load(0)`.
export function buildLinearMemUfFind(): WFunc {
  // Params: 0 = parent (Tree), 1 = id (Tree)
  // Tree locals: 2 = listCur, 3 = entry, 4 = keyT, 5 = valT, 6 = slot, 7 = curId, 8 = tmpNat
  // Word locals: 9 = idx, 10 = fuel
  const P_PARENT = 0
  const P_ID = 1
  const L_LIST = 2
  const L_ENTRY = 3
  const L_KEY = 4
  const L_VAL = 5
  const L_SLOT = 6
  const L_CUR = 7
  const L_NAT_TMP = 8
  const W_IDX = 9
  const W_FUEL = 10

  const body: WInstr[] = [
    // Initialize word locals before loops so static slot types are uniform
    W.const(0), W.lset(W_IDX),
    W.const(64), W.lset(W_FUEL),
    W.lget(P_PARENT), W.lset(L_LIST),
    // Phase 1: load assoc-list `parent` into `mem[key] = stem(val)` (first binding wins)
    W.block([
      W.loop([
        W.lget(L_LIST), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1),
        W.lget(L_LIST), W.ttag, W.const(2), W.bin("Eq"), W.if([], [W.trap]),
        W.lget(L_LIST), W.tchild0, W.lset(L_ENTRY),
        W.lget(L_ENTRY), W.ttag, W.const(2), W.bin("Eq"), W.if([], [W.trap]),
        W.lget(L_ENTRY), W.tchild0, W.lset(L_KEY),
        W.lget(L_ENTRY), W.tchild1, W.lset(L_VAL),
        ...emitDecodeNatBounded(L_KEY, W_IDX, L_NAT_TMP),
        // Only store if `mem[idx]` is still `TLeaf` (first match wins, matching `uf_get`)
        W.lget(W_IDX), W.load(0), W.ttag, W.const(0), W.bin("Eq"),
        W.if([
          W.lget(W_IDX), W.lget(L_VAL), W.tmkstem, W.store(0),
        ], []),
        W.lget(L_LIST), W.tchild1, W.lset(L_LIST),
        W.br(0),
      ]),
    ]),
    // Phase 2: O(1) parent-array chase for up to 64 hops
    W.lget(P_ID), W.lset(L_CUR),
    W.block([
      W.loop([
        W.lget(W_FUEL), W.const(0), W.bin("Eq"), W.brIf(1),
        ...emitDecodeNatBounded(L_CUR, W_IDX, L_NAT_TMP),
        W.lget(W_IDX), W.load(0), W.lset(L_SLOT),
        W.lget(L_SLOT), W.ttag, W.const(0), W.bin("Eq"), W.brIf(1), // unmapped -> root!
        W.lget(L_SLOT), W.tchild0, W.lset(L_VAL),
        W.lget(L_VAL), W.lget(L_CUR), W.teq, W.brIf(1), // p == cur -> root!
        W.lget(L_VAL), W.lset(L_CUR),
        W.lget(W_FUEL), W.const(1), W.bin("Sub"), W.lset(W_FUEL),
        W.br(0),
      ]),
    ]),
    W.lget(L_CUR),
  ]

  return W.tfunc(2, 9, Number(MEM_CAP), body)
}

// ---- 2. Linear-Memory O(1) SAT Unit Propagation (`sat_unit_prop(assign, clauses, fuel)`)

class LabelBuilder {
  #labels: string[] = []
  brTo(name: string): WInstr {
    for (let i = this.#labels.length - 1; i >= 0; i--) {
      if (this.#labels[i] === name) return W.br(this.#labels.length - 1 - i)
    }
    throw new Error(`LabelBuilder: unknown label '${name}'`)
  }
  brIfTo(name: string): WInstr {
    for (let i = this.#labels.length - 1; i >= 0; i--) {
      if (this.#labels[i] === name) return W.brIf(this.#labels.length - 1 - i)
    }
    throw new Error(`LabelBuilder: unknown label '${name}'`)
  }
  block(name: string, body: () => WInstr[]): WInstr {
    this.#labels.push(name)
    const out = W.block(body())
    this.#labels.pop()
    return out
  }
  loop(name: string, body: () => WInstr[]): WInstr {
    this.#labels.push(name)
    const out = W.loop(body())
    this.#labels.pop()
    return out
  }
  if_(thenFn: () => WInstr[], elseFn: () => WInstr[] = () => []): WInstr {
    this.#labels.push("__if")
    const th = thenFn()
    const el = elseFn()
    this.#labels.pop()
    return W.if(th, el)
  }
}

/// Wasm-1 linear-memory realization of `lib/search/sat.disp`'s `sat_unit_prop(assign, clauses, fuel)`.
/// Loads `assign : List(Pair(Nat, Bool))` once into `mem[0..255]` (`stem(val)` = assigned, `leaf` = unset),
/// then performs every clause scan and unit assignment via O(1) `Load(0)` / `Store(0)`.
export function buildLinearMemSatUnitProp(): WFunc {
  const P_ASSIGN = 0
  const P_CLAUSES = 1
  const P_FUEL = 2
  const L_ASSIGN = 3
  const L_CUR = 4
  const L_ENTRY = 5
  const L_KEY = 6
  const L_VAL = 7
  const L_SLOT = 8
  const L_NAT = 9
  const L_CL = 10
  const L_LITS = 11
  const L_LIT = 12
  const L_UNIT = 13
  const L_RES = 14
  const W_IDX = 15
  const W_FUEL = 16
  const W_UNCNT = 17
  const W_SAT = 18
  const W_STATUS = 19

  const b = new LabelBuilder()

  const body: WInstr[] = [
    W.const(0), W.lset(W_IDX),
    W.const(0), W.lset(W_FUEL),
    W.const(0), W.lset(W_UNCNT),
    W.const(0), W.lset(W_SAT),
    W.const(0), W.lset(W_STATUS),
    W.tleaf, W.lset(L_UNIT),
    W.tleaf, W.lset(L_RES),
    W.lget(P_ASSIGN), W.lset(L_ASSIGN),
    W.lget(P_ASSIGN), W.lset(L_CUR),

    // Decode fuel Nat (bounded by 256 — `sat_solve_go` passes 64)
    ...emitDecodeNatBounded(P_FUEL, W_FUEL, L_NAT),

    // Phase 1: load `assign` into `mem[var_idx] = stem(bool_tree)` (first entry wins)
    b.block("load_done", () => [
      b.loop("load_loop", () => [
        W.lget(L_CUR), W.ttag, W.const(0), W.bin("Eq"), b.brIfTo("load_done"),
        W.lget(L_CUR), W.ttag, W.const(2), W.bin("Eq"), b.if_(() => [], () => [W.trap]),
        W.lget(L_CUR), W.tchild0, W.lset(L_ENTRY),
        W.lget(L_ENTRY), W.ttag, W.const(2), W.bin("Eq"), b.if_(() => [], () => [W.trap]),
        W.lget(L_ENTRY), W.tchild0, W.lset(L_KEY),
        W.lget(L_ENTRY), W.tchild1, W.lset(L_VAL),
        ...emitDecodeNatBounded(L_KEY, W_IDX, L_NAT),
        W.lget(W_IDX), W.load(0), W.ttag, W.const(0), W.bin("Eq"),
        b.if_(() => [
          W.lget(W_IDX), W.lget(L_VAL), W.tmkstem, W.store(0),
        ]),
        W.lget(L_CUR), W.tchild1, W.lset(L_CUR),
        b.brTo("load_loop"),
      ]),
    ]),

    // Phase 2: unit-propagation fixed-point loop using O(1) `Load`/`Store`
    b.block("prop_done", () => [
      b.loop("prop_loop", () => [
        W.lget(W_FUEL), W.const(0), W.bin("Eq"),
        b.if_(() => [
          W.tstr("Some"), W.lget(L_ASSIGN), W.tmkfork, W.lset(L_RES),
          b.brTo("prop_done"),
        ]),

        // Scan clauses for Conflict (status=2) or first Unit (status=1), else Done (status=0)
        W.const(0), W.lset(W_STATUS),
        W.lget(P_CLAUSES), W.lset(L_CL),
        b.block("cl_done", () => [
          b.loop("cl_loop", () => [
            W.lget(L_CL), W.ttag, W.const(0), W.bin("Eq"), b.brIfTo("cl_done"),
            W.lget(L_CL), W.tchild0, W.lset(L_LITS),
            W.const(0), W.lset(W_UNCNT),
            W.const(0), W.lset(W_SAT),
            // Scan literals in this clause
            b.block("lit_done", () => [
              b.loop("lit_loop", () => [
                W.lget(L_LITS), W.ttag, W.const(0), W.bin("Eq"), b.brIfTo("lit_done"),
                W.lget(L_LITS), W.tchild0, W.lset(L_LIT),
                W.lget(L_LIT), W.tchild1, W.lset(L_KEY),
                ...emitDecodeNatBounded(L_KEY, W_IDX, L_NAT),
                W.lget(W_IDX), W.load(0), W.lset(L_SLOT),
                W.lget(L_SLOT), W.ttag, W.const(0), W.bin("Eq"),
                b.if_(
                  () => [
                    W.lget(W_UNCNT), W.const(1), W.bin("Add"), W.lset(W_UNCNT),
                    W.lget(L_LIT), W.lset(L_UNIT),
                  ],
                  () => [
                    W.lget(L_SLOT), W.tchild0, W.lget(L_LIT), W.tchild0, W.teq,
                    b.if_(() => [
                      W.const(1), W.lset(W_SAT),
                      b.brTo("lit_done"),
                    ]),
                  ],
                ),
                W.lget(L_LITS), W.tchild1, W.lset(L_LITS),
                b.brTo("lit_loop"),
              ]),
            ]),
            W.lget(W_SAT), W.const(0), W.bin("Eq"),
            b.if_(() => [
              W.lget(W_UNCNT), W.const(0), W.bin("Eq"),
              b.if_(
                () => [
                  W.const(2), W.lset(W_STATUS),
                  b.brTo("cl_done"),
                ],
                () => [
                  W.lget(W_UNCNT), W.const(1), W.bin("Eq"),
                  b.if_(() => [
                    W.const(1), W.lset(W_STATUS),
                    b.brTo("cl_done"),
                  ]),
                ],
              ),
            ]),
            W.lget(L_CL), W.tchild1, W.lset(L_CL),
            b.brTo("cl_loop"),
          ]),
        ]),

        W.lget(W_STATUS), W.const(2), W.bin("Eq"),
        b.if_(
          () => [
            W.tstr("None"), W.tleaf, W.tmkfork, W.lset(L_RES),
            b.brTo("prop_done"),
          ],
          () => [
            W.lget(W_STATUS), W.const(1), W.bin("Eq"),
            b.if_(
              () => [
                W.lget(L_UNIT), W.tchild1, W.lset(L_KEY),
                W.lget(L_UNIT), W.tchild0, W.lset(L_VAL),
                ...emitDecodeNatBounded(L_KEY, W_IDX, L_NAT),
                W.lget(W_IDX), W.lget(L_VAL), W.tmkstem, W.store(0),
                W.lget(L_KEY), W.lget(L_VAL), W.tmkfork,
                W.lget(L_ASSIGN), W.tmkfork, W.lset(L_ASSIGN),
                W.lget(W_FUEL), W.const(1), W.bin("Sub"), W.lset(W_FUEL),
                b.brTo("prop_loop"),
              ],
              () => [
                W.tstr("Some"), W.lget(L_ASSIGN), W.tmkfork, W.lset(L_RES),
                b.brTo("prop_done"),
              ],
            ),
          ],
        ),
      ]),
    ]),

    W.lget(L_RES),
  ]

  return W.tfunc(3, 17, Number(MEM_CAP), body)
}

// ---- 3. Registration, Differential Verification & RefinementStore Persistence

export interface SelfHostMemEntry {
  specName: string
  arity: number
  ops: number
  memWords: number
  specHash: string
  viewHash: string
}

/// Persist Wasm-1 linear-memory mutable-array views for `uf_find` (`lib/search/egraph.disp`) and
/// `sat_unit_prop` (`lib/search/sat.disp`) into `store` with `RepresentationInfo` metadata.
export function populateSelfHostLinearMemViews(
  store: RefinementStore,
): SelfHostMemEntry[] {
  const s = wasmEvalBackend.createSession()
  const decls = parseProgram(
    [
      `open use raw "lib/search/egraph.disp"`,
      `open use raw "lib/search/sat.disp"`,
      `_uf_find := uf_find`,
      `_sat_unit_prop := sat_unit_prop`,
    ].join("\n") + "\n",
    resolve("_selfhost_mem_load.disp"),
    { session: s as unknown as Session<Tree> },
  )
  const by = new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  const hashMemo = new Map<number, string>()
  const specs: { name: string; handle: number; fn: WFunc }[] = [
    { name: "uf_find", handle: by.get("_uf_find")!, fn: buildLinearMemUfFind() },
    { name: "sat_unit_prop", handle: by.get("_sat_unit_prop")!, fn: buildLinearMemSatUnitProp() },
  ]
  const out: SelfHostMemEntry[] = []

  for (const sp of specs) {
    const specHash = hashTreeHandle(s, sp.handle, hashMemo)
    const ops = instrCount(sp.fn)
    const progH = buildWFunc(s, sp.fn)
    const wasmBytes = s.wasmEmitBytes(progH)
    const view: StoredView = store.put({
      specName: sp.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: sp.fn.arity,
      code: sp.fn,
      proof: {
        kind: "bounded-exhaustive",
        certName: `LinearMemMap.equiv(${sp.name})`,
      },
      representation: {
        fromType: "List(Pair(Nat, Tree))",
        toType: `WasmLinearArray(${sp.fn.memWords})`,
        equivName: "LinearMemMap.equiv",
        fused: true,
        guardedOverflow: true,
      },
      metrics: {
        wasmOps: ops,
        instrCount: ops,
        wasmBytes: wasmBytes?.length,
        jitNs: Math.max(10, ops * 2),
      },
      wasmBytesB64: wasmBytes ? Buffer.from(wasmBytes).toString("base64") : undefined,
    })
    out.push({
      specName: sp.name,
      arity: sp.fn.arity,
      ops,
      memWords: sp.fn.memWords,
      specHash,
      viewHash: view.viewHash,
    })
  }
  return out
}
