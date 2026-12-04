// Tier-2 Wasm-0/1 realization of `lib/kernel/engine/base_steps.disp`'s `advance_ev`
// plus 4-way differential verification (pure Disp == graded == Cranelift JIT == V8)
// and `RefinementStore` persistence (keyed by Merkle SHA-256 of `advance_ev`).
//
// Zero hardcoded combinator trees or kernel hooks in `src/`: `advance_ev` receives
// `EV_FAST_CONSTS` as arg 0, and `src/run.ts --opt-objective=x86-latency` loads this
// view automatically from `RefinementStore` whenever `base_steps.disp` elaborates.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Session } from "../../../src/eval/types.js"
import type { Tree } from "../../../src/eval/eager.js"
import { wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import {
  DEFAULT_STORE_DIR,
  RefinementStore,
  hashTreeHandle,
  type StoredView,
} from "../../../src/opt/store.js"
import {
  W,
  buildWFunc,
  instrCount,
  readWFunc,
  treeBuilder,
  type WFunc,
  type WInstr,
} from "./ast.js"
import { v8TreeModule } from "./verifier.js"

// ---- Local indices for `wtAdvanceEv` (arity 4: E, fuel, m0, consts)
const L_E = 0
const L_FUEL = 1
const L_M = 2
const L_CONSTS = 3

// Unpacked `EV_FAST_CONSTS` (13 entries)
const C_TREE_EQ = 4
const C_DRIVE_TYPE = 5
const C_AS_APPLY = 6
const C_PRIM_APPLY = 7
const C_FIX_SIG = 8
const C_SHAPE_ID = 9
const C_RUN = 10
const C_DONE = 11
const C_DELIVER = 12
const C_LAZY = 13
const C_TO = 14
const C_RES = 15
const C_S = 16

// Unpacked 4-field `Eval` (`pair(app, pair(resolve, pair(eq, ext)))`)
const E_APP = 17
const E_FN_MAP = 18

// Word locals (initialized to `Const 0` before any loop so static slot types stay unified)
const W_HAS_RES = 19
const W_IS_PRUNED = 20
const W_TMP = 21

// Tree scratch locals
const T_F = 22
const T_X = 23
const T_STACK = 24
const T_FL = 25
const T_C = 26
const T_B = 27
const T_A = 28
const T_TT = 29
const T_CUR = 30

const NUM_LOCALS = 27 // 4 args + 27 extra = 31 locals (indices 0..30)

const lg = W.lget
const ls = W.lset
const cn = (v: number | bigint) => W.const(v)

// ---- Label-tracked structured control-flow builder (prevents manual `Br` depth errors)

class BlockBuilder {
  #labels: string[] = []

  brTo(name: string): WInstr {
    for (let i = this.#labels.length - 1; i >= 0; i--) {
      if (this.#labels[i] === name) {
        return W.br(this.#labels.length - 1 - i)
      }
    }
    throw new Error(`BlockBuilder: unknown label '${name}' (stack: ${this.#labels.join(", ")})`)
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

// ---- Composable Val-box instruction macros (matching `lib/kernel/engine/val.disp`)

/// Push 1 iff `Val.is_sym(local[idx])` (`TTag == 2 && TTag(TChild0) == 2`), else 0. Stack: +1 Word.
function pushIsVSym(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(2), W.bin("Eq"),
    W.if([lg(idx), W.tchild0, W.ttag, cn(2), W.bin("Eq")], [cn(0)]),
  ]
}

/// Push 1 iff `Val.is_leaf(local[idx])` (`TTag == 1 && TTag(TChild0) == 0`), else 0. Stack: +1 Word.
function pushVIsLeaf(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if([lg(idx), W.tchild0, W.ttag, cn(0), W.bin("Eq")], [cn(0)]),
  ]
}

/// Push 1 iff `Val.is_stem(local[idx])` (`Conc(stem)` or `StemV`), else 0. Stack: +1 Word.
function pushVIsStem(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if(
      [lg(idx), W.tchild0, W.ttag, cn(1), W.bin("Eq")],
      [
        lg(idx), W.ttag, cn(2), W.bin("Eq"),
        W.if([lg(idx), W.tchild0, W.ttag, cn(0), W.bin("Eq")], [cn(0)]),
      ],
    ),
  ]
}

/// Push 1 iff `Val.is_fork(local[idx])` (`Conc(fork)` or `ForkV`), else 0. Stack: +1 Word.
function pushVIsFork(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if(
      [lg(idx), W.tchild0, W.ttag, cn(2), W.bin("Eq")],
      [
        lg(idx), W.ttag, cn(2), W.bin("Eq"),
        W.if([lg(idx), W.tchild0, W.ttag, cn(1), W.bin("Eq")], [cn(0)]),
      ],
    ),
  ]
}

/// Push 1 iff `Val.is_stem_v(local[idx])` (`TTag == 2 && TTag(TChild0) == 0`), else 0. Stack: +1 Word.
function pushVIsStemV(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(2), W.bin("Eq"),
    W.if([lg(idx), W.tchild0, W.ttag, cn(0), W.bin("Eq")], [cn(0)]),
  ]
}

/// Push `Val.left(local[idx])` as Tree. Stack: +1 Tree.
function pushVLeft(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if([lg(idx), W.tchild0, W.tchild0, W.tmkstem], [lg(idx), W.tchild1, W.tchild0]),
  ]
}

/// Push `Val.right(local[idx])` as Tree (valid for `Val.is_fork`). Stack: +1 Tree.
function pushVRight(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if([lg(idx), W.tchild0, W.tchild1, W.tmkstem], [lg(idx), W.tchild1, W.tchild1]),
  ]
}

/// Push `Val.child(local[idx])` as Tree (valid for `Val.is_stem`). Stack: +1 Tree.
function pushVChild(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if([lg(idx), W.tchild0, W.tchild0, W.tmkstem], [lg(idx), W.tchild1]),
  ]
}

/// Push 1 iff `Val.k_shaped(local[idx])` (`Conc(fork(leaf, _))` or `ForkV(Conc(leaf), _)`), else 0.
function pushVKShaped(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if(
      [
        lg(idx), W.tchild0, W.ttag, cn(2), W.bin("Eq"),
        W.if([lg(idx), W.tchild0, W.tchild0, W.ttag, cn(0), W.bin("Eq")], [cn(0)]),
      ],
      [
        lg(idx), W.ttag, cn(2), W.bin("Eq"),
        W.if(
          [
            lg(idx), W.tchild0, W.ttag, cn(1), W.bin("Eq"),
            W.if(
              [
                lg(idx), W.tchild1, W.tchild0, W.ttag, cn(1), W.bin("Eq"),
                W.if([lg(idx), W.tchild1, W.tchild0, W.tchild0, W.ttag, cn(0), W.bin("Eq")], [cn(0)]),
              ],
              [cn(0)],
            ),
          ],
          [cn(0)],
        ),
      ],
    ),
  ]
}

/// Push 1 iff `Val.is_fix_fn(local[idx])`, else 0. Stack: +1 Word.
function pushVIsFixFn(idx: number): WInstr[] {
  return [
    lg(idx), W.ttag, cn(1), W.bin("Eq"),
    W.if(
      [
        lg(idx), W.tchild0, W.ttag, cn(2), W.bin("Eq"),
        W.if([lg(idx), W.tchild0, W.tchild0, lg(C_FIX_SIG), W.tchild0, W.teq], [cn(0)]),
      ],
      [
        lg(idx), W.ttag, cn(2), W.bin("Eq"),
        W.if(
          [
            lg(idx), W.tchild0, W.ttag, cn(1), W.bin("Eq"),
            W.if([lg(idx), W.tchild1, W.tchild0, lg(C_FIX_SIG), W.teq], [cn(0)]),
          ],
          [cn(0)],
        ),
      ],
    ),
  ]
}

/// Push `Val.stem(local[cIdx])`. Stack: +1 Tree.
function pushVStem(cIdx: number): WInstr[] {
  return [
    lg(cIdx), W.ttag, cn(1), W.bin("Eq"),
    W.if([lg(cIdx), W.tmkstem], [W.tleaf, lg(cIdx), W.tmkfork]),
  ]
}

/// Push `Val.fork(local[lIdx], local[rIdx])`. Stack: +1 Tree.
function pushVFork(lIdx: number, rIdx: number): WInstr[] {
  return [
    lg(lIdx), W.ttag, cn(1), W.bin("Eq"),
    lg(rIdx), W.ttag, cn(1), W.bin("Eq"),
    W.bin("And"),
    W.if(
      [lg(lIdx), W.tchild0, lg(rIdx), W.tchild0, W.tmkfork, W.tmkstem],
      [lg(T_TT), lg(lIdx), lg(rIdx), W.tmkfork, W.tmkfork],
    ),
  ]
}

/// Store `is_fork(E_FN_MAP) && is_found(app_lookup(E_FN_MAP, local[fIdx]))` into `W_TMP` (0 or 1).
function checkFnHooked(bb: BlockBuilder, fIdx: number): WInstr[] {
  return [
    cn(0), ls(W_TMP),
    lg(E_FN_MAP), W.ttag, cn(2), W.bin("Eq"),
    bb.if_(() => [
      lg(E_FN_MAP), ls(T_CUR),
      bb.block("fnScanDone", () => [
        bb.loop("fnScanLoop", () => [
          lg(T_CUR), W.ttag, cn(2), W.bin("Eq"),
          bb.if_(
            () => [
              lg(T_CUR), W.tchild0, W.tchild0, lg(fIdx), W.teq,
              bb.if_(
                () => [cn(1), ls(W_TMP), bb.brTo("fnScanDone")],
                () => [lg(T_CUR), W.tchild1, ls(T_CUR), bb.brTo("fnScanLoop")],
              ),
            ],
            () => [bb.brTo("fnScanDone")],
          ),
        ]),
      ]),
    ]),
  ]
}

function setMRun(fCode: WInstr[], xCode: WInstr[], stackCode: WInstr[]): WInstr[] {
  return [
    lg(C_RUN),
    ...fCode, ...xCode, W.tmkfork,
    ...stackCode, W.tmkfork,
    W.tmkfork, ls(L_M),
  ]
}

function setMDeliver(vCode: WInstr[], stackCode: WInstr[]): WInstr[] {
  return [
    lg(C_DELIVER),
    ...vCode, ...stackCode, W.tmkfork,
    W.tmkfork, ls(L_M),
  ]
}

/// Native Cranelift / V8 `WTFunc` for `lib/kernel/engine/base_steps.disp`'s
/// `advance_ev(E, fuel, m0, EV_FAST_CONSTS) -> pair(fuel_left, m)`.
export function wtAdvanceEv(): WFunc {
  const bb = new BlockBuilder()

  // Unpack `EV_FAST_CONSTS`:
  // pair(Val.tree_eq, pair(v_drive_type, pair(Val.as_apply, pair(Val.prim_apply,
  //   pair(Val.conc(fix_sig), pair(Val.shape_id, pair("Run", pair("Done", pair("Deliver",
  //   pair("Lazy", pair("To", pair("Res", "S"))))))))))))
  const unpackConsts: WInstr[] = [
    lg(L_CONSTS), ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_TREE_EQ), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_DRIVE_TYPE), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_AS_APPLY), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_PRIM_APPLY), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_FIX_SIG), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_SHAPE_ID), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_RUN), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_DONE), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_DELIVER), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_LAZY), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_TO), lg(T_CUR), W.tchild1, ls(T_CUR),
    lg(T_CUR), W.tchild0, ls(C_RES),
    lg(T_CUR), W.tchild1, ls(C_S),
    W.tleaf, W.tmkstem, ls(T_TT),
  ]

  // Unpack 4-field `E = pair(app, pair(resolve, pair(eq, ext)))`
  const unpackEval: WInstr[] = [
    lg(L_E), W.tchild0, ls(E_APP),
    // W_HAS_RES = (TTag(E.resolve) != 0)
    lg(L_E), W.tchild1, W.tchild0, W.ttag, cn(0), W.bin("Eq"), cn(1), W.bin("Xor"), ls(W_HAS_RES),
    // Initialize word locals & default E_FN_MAP = TLeaf
    cn(0), ls(W_IS_PRUNED),
    cn(0), ls(W_TMP),
    W.tleaf, ls(E_FN_MAP),
    // 4-state E_APP: `t` (empty), `t(t)` (pruned), `t(sym_map)`, `pair(sym_map, fn_map)`
    lg(E_APP), W.ttag, cn(1), W.bin("Eq"),
    bb.if_(
      () => [
        lg(E_APP), W.tchild0, W.ttag, cn(0), W.bin("Eq"),
        bb.if_(() => [cn(1), ls(W_IS_PRUNED)]),
      ],
      () => [
        lg(E_APP), W.ttag, cn(2), W.bin("Eq"),
        bb.if_(() => [lg(E_APP), W.tchild1, ls(E_FN_MAP)]),
      ],
    ),
  ]

  const mainBody = bb.block("doneBlock", () => [
    bb.loop("mainLoop", () => [
      // Phase A: Deliver + Settle loop
      bb.block("settleBlock", () => [
        bb.loop("settleLoop", () => [
          lg(L_M), W.ttag, cn(2), W.bin("Eq"),
          bb.if_(() => [], () => [bb.brTo("doneBlock")]),

          // Case 1: m.fst == "Deliver"
          lg(L_M), W.tchild0, lg(C_DELIVER), W.teq,
          bb.if_(() => [
            lg(L_M), W.tchild1, W.tchild0, ls(T_F),
            lg(L_M), W.tchild1, W.tchild1, ls(T_STACK),
            bb.loop("deliverLoop", () => [
              lg(T_STACK), W.ttag, cn(0), W.bin("Eq"),
              bb.if_(() => [
                lg(C_DONE), lg(T_F), W.tmkfork, ls(L_M),
                bb.brTo("doneBlock"),
              ]),
              lg(T_STACK), W.tchild0, ls(T_FL), // fr
              lg(T_STACK), W.tchild1, ls(T_C),  // rest
              lg(T_FL), W.tchild0, ls(T_A),     // fr.fst

              // MFrame.To(arg)
              lg(T_A), lg(C_TO), W.teq,
              bb.if_(() => [
                ...setMRun([lg(T_F)], [lg(T_FL), W.tchild1], [lg(T_C)]),
                bb.brTo("settleLoop"),
              ]),

              // MFrame.Res(func)
              lg(T_A), lg(C_RES), W.teq,
              bb.if_(() => [
                ...setMRun([lg(T_FL), W.tchild1], [lg(T_F)], [lg(T_C)]),
                bb.brTo("settleLoop"),
              ]),

              // MFrame.S(fb, fx)
              lg(T_FL), W.tchild1, W.tchild0, ls(T_B), // fb
              lg(T_FL), W.tchild1, W.tchild1, ls(T_X), // fx
              ...pushVKShaped(T_B),
              bb.if_(() => [
                ...setMRun([lg(T_F)], pushVRight(T_B), [lg(T_C)]),
                bb.brTo("settleLoop"),
              ]),
              lg(W_HAS_RES),
              bb.if_(() => [
                ...pushIsVSym(T_F),
                bb.if_(() => [
                  ...setMDeliver([lg(T_F)], [lg(T_STACK)]),
                  bb.brTo("doneBlock"),
                ]),
              ]),
              ...pushVIsFork(T_F),
              bb.if_(() => [
                ...pushVLeft(T_F), ls(T_FL),
                ...pushVIsLeaf(T_FL),
                bb.if_(
                  () => [
                    ...pushVRight(T_F), ls(T_F),
                    lg(T_C), ls(T_STACK),
                    bb.brTo("deliverLoop"),
                  ],
                  () => [
                    ...setMRun(
                      [lg(T_B)],
                      [lg(T_X)],
                      [lg(C_RES), lg(T_F), W.tmkfork, lg(T_C), W.tmkfork],
                    ),
                    bb.brTo("settleLoop"),
                  ],
                ),
              ]),
              ...pushIsVSym(T_F),
              bb.if_(() => [
                lg(C_LAZY), lg(T_F), lg(T_STACK), W.tmkfork, W.tmkfork, ls(L_M),
                bb.brTo("doneBlock"),
              ]),
              ...setMRun(
                [lg(T_B)],
                [lg(T_X)],
                [lg(C_RES), lg(T_F), W.tmkfork, lg(T_C), W.tmkfork],
              ),
              bb.brTo("settleLoop"),
            ]),
          ]),

          // Case 2: m.fst == "Run"
          lg(L_M), W.tchild0, lg(C_RUN), W.teq,
          bb.if_(
            () => [
              lg(L_M), W.tchild1, W.tchild0, W.tchild0, ls(T_F),
              lg(L_M), W.tchild1, W.tchild0, W.tchild1, ls(T_X),
              lg(L_M), W.tchild1, W.tchild1, ls(T_STACK),
              // Val.is_conc(f)
              lg(T_F), W.ttag, cn(1), W.bin("Eq"),
              bb.if_(() => [
                lg(T_F), W.tchild0, ls(T_FL),
                // is_leaf(fr) -> Deliver(Val.stem(x), stack)
                lg(T_FL), W.ttag, cn(0), W.bin("Eq"),
                bb.if_(() => [
                  ...setMDeliver(pushVStem(T_X), [lg(T_STACK)]),
                  bb.brTo("settleLoop"),
                ]),
                // is_stem(fr) -> Deliver(Val.fork(Val.conc(stem_child(fr)), x), stack)
                lg(T_FL), W.ttag, cn(1), W.bin("Eq"),
                bb.if_(() => [
                  lg(T_FL), W.tchild0, W.tmkstem, ls(T_A),
                  ...setMDeliver(pushVFork(T_A, T_X), [lg(T_STACK)]),
                  bb.brTo("settleLoop"),
                ]),
                // is_fork(fr) -> settled!
                bb.brTo("settleBlock"),
              ]),
              // Val.is_stem_v(f) -> Deliver(Val.fork(f.snd, x), stack)
              ...pushVIsStemV(T_F),
              bb.if_(() => [
                lg(T_F), W.tchild1, ls(T_A),
                ...setMDeliver(pushVFork(T_A, T_X), [lg(T_STACK)]),
                bb.brTo("settleLoop"),
              ]),
              // ForkV or Sym -> settled!
              bb.brTo("settleBlock"),
            ],
            () => [bb.brTo("doneBlock")],
          ),
        ]),
      ]),

      // Phase B: One pure Val step (T_F, T_X, T_STACK are live from settled Run)
      lg(W_IS_PRUNED),
      bb.if_(() => [bb.brTo("doneBlock")]),
      lg(L_FUEL), W.ttag, cn(0), W.bin("Eq"),
      bb.if_(() => [bb.brTo("doneBlock")]),
      ...pushIsVSym(T_F),
      bb.if_(() => [bb.brTo("doneBlock")]),
      ...checkFnHooked(bb, T_F),
      lg(W_TMP),
      bb.if_(() => [bb.brTo("doneBlock")]),

      ...pushVLeft(T_F), ls(T_FL),

      // 1. K-rule: Val.is_leaf(fl)
      ...pushVIsLeaf(T_FL),
      bb.if_(() => [
        lg(L_FUEL), W.tchild1, ls(L_FUEL),
        ...setMDeliver(pushVRight(T_F), [lg(T_STACK)]),
        bb.brTo("mainLoop"),
      ]),

      // 2. S-rule: Val.is_stem(fl)
      ...pushVIsStem(T_FL),
      bb.if_(() => [
        ...pushVChild(T_FL), ls(T_C),
        ...pushVRight(T_F), ls(T_B),
        ...pushVKShaped(T_C),
        bb.if_(() => [
          ...pushVKShaped(T_B),
          bb.if_(
            () => [
              lg(L_FUEL), W.tchild1, ls(L_FUEL),
              ...setMRun(pushVRight(T_C), pushVRight(T_B), [lg(T_STACK)]),
              bb.brTo("mainLoop"),
            ],
            () => [
              ...pushVRight(T_C), ls(T_A), // v = Val.right(c)
              ...pushIsVSym(T_A),
              bb.if_(() => [bb.brTo("doneBlock")]),
              ...pushVIsFork(T_A),
              bb.if_(() => [
                ...pushVLeft(T_A), ls(T_CUR),
                ...pushVIsLeaf(T_CUR),
                bb.if_(() => [
                  lg(L_FUEL), W.tchild1, ls(L_FUEL),
                  ...setMDeliver(pushVRight(T_A), [lg(T_STACK)]),
                  bb.brTo("mainLoop"),
                ]),
              ]),
              lg(W_HAS_RES),
              bb.if_(() => [
                ...pushIsVSym(T_X),
                bb.if_(() => [bb.brTo("doneBlock")]),
              ]),
              lg(L_FUEL), W.tchild1, ls(L_FUEL),
              ...setMRun(
                [lg(T_B)],
                [lg(T_X)],
                [lg(C_RES), lg(T_A), W.tmkfork, lg(T_STACK), W.tmkfork],
              ),
              bb.brTo("mainLoop"),
            ],
          ),
        ]),

        // Yield on Val.tree_eq
        lg(T_F), lg(C_TREE_EQ), W.teq,
        bb.if_(() => [bb.brTo("doneBlock")]),

        // Yield on drive_type / as_apply / prim_apply with k_shaped(b)
        ...pushVKShaped(T_B),
        bb.if_(() => [
          lg(T_C), lg(C_DRIVE_TYPE), W.teq,
          lg(T_C), lg(C_AS_APPLY), W.teq,
          W.bin("Or"),
          lg(T_C), lg(C_PRIM_APPLY), W.teq,
          W.bin("Or"),
          bb.if_(() => [bb.brTo("doneBlock")]),
        ]),

        // Yield on Sym x0 when has_res or Val.is_fix_fn(f)
        ...pushIsVSym(T_X),
        bb.if_(() => [
          lg(W_HAS_RES),
          ...pushVIsFixFn(T_F),
          W.bin("Or"),
          bb.if_(() => [bb.brTo("doneBlock")]),
        ]),

        // General S step
        lg(L_FUEL), W.tchild1, ls(L_FUEL),
        ...setMRun(
          [lg(T_C)],
          [lg(T_X)],
          [lg(C_S), lg(T_B), lg(T_X), W.tmkfork, W.tmkfork, lg(T_STACK), W.tmkfork],
        ),
        bb.brTo("mainLoop"),
      ]),

      // 3. SymHead: Val.is_sym(fl) -> yield
      ...pushIsVSym(T_FL),
      bb.if_(() => [bb.brTo("doneBlock")]),

      // 4. Val.shape_id
      lg(T_F), lg(C_SHAPE_ID), W.teq,
      bb.if_(() => [
        lg(W_HAS_RES),
        bb.if_(() => [
          ...pushIsVSym(T_X),
          bb.if_(() => [bb.brTo("doneBlock")]),
        ]),
        lg(L_FUEL), W.tchild1, ls(L_FUEL),
        ...setMDeliver([lg(T_X)], [lg(T_STACK)]),
        bb.brTo("mainLoop"),
      ]),

      // 5. Triage (fl is fork)
      ...pushIsVSym(T_X),
      bb.if_(() => [bb.brTo("doneBlock")]),
      lg(L_FUEL), W.tchild1, ls(L_FUEL),
      ...pushVIsLeaf(T_X),
      bb.if_(() => [
        ...setMDeliver(pushVLeft(T_FL), [lg(T_STACK)]),
        bb.brTo("mainLoop"),
      ]),
      ...pushVIsStem(T_X),
      bb.if_(
        () => [
          ...setMRun(pushVRight(T_FL), pushVChild(T_X), [lg(T_STACK)]),
          bb.brTo("mainLoop"),
        ],
        () => [
          ...setMRun(
            pushVRight(T_F),
            pushVLeft(T_X),
            [lg(C_TO), ...pushVRight(T_X), W.tmkfork, lg(T_STACK), W.tmkfork],
          ),
          bb.brTo("mainLoop"),
        ],
      ),
    ]),
  ])

  return W.tfunc(4, NUM_LOCALS, 0, [
    ...unpackConsts,
    ...unpackEval,
    mainBody,
    lg(L_FUEL), lg(L_M), W.tmkfork,
  ])
}

// ---- Spec loader & 4-way differential verifier (Disp == graded == Cranelift JIT == V8)

export interface AdvanceEvHandles {
  advanceEv: number
  evFastConsts: number
  eCheckBase: number
  valTreeEq: number
  vDriveType: number
  valAsApply: number
  valPrimApply: number
  valShapeId: number
  valTrue: number
  valFalse: number
  valLeaf: number
  fixFn: number
  natAdd: number
  nat3: number
  nat4: number
  withSubst: number
  onVal: number
  pruneEv: number
  mkPrim: number
  asFn: number
  driveType: number
}

/// Elaborate `lib/kernel/engine/base_steps.disp` in `session` and return the live handles
/// needed to hash, differentially verify, and record `advance_ev`.
export function loadAdvanceEvHandles(session: WasmEvalSession): AdvanceEvHandles {
  const src = [
    `open use raw "${resolve("lib/prelude.disp")}"`,
    `open use raw "${resolve("lib/nat.disp")}"`,
    `open use raw "${resolve("lib/list.disp")}"`,
    `open use raw "${resolve("lib/machine.disp")}"`,
    `open use raw "${resolve("lib/kernel/engine/val.disp")}"`,
    `open use raw "${resolve("lib/kernel/engine/eval.disp")}"`,
    `open use raw "${resolve("lib/kernel/engine/base_steps.disp")}"`,
    `_advance_ev := advance_ev`,
    `_consts := EV_FAST_CONSTS`,
    `_e_base := E_check_base`,
    `_v_teq := Val.tree_eq`,
    `_v_drv := Val.conc(drive_type)`,
    `_v_as := Val.as_apply`,
    `_v_prim := Val.prim_apply`,
    `_v_sid := Val.shape_id`,
    `_v_true := Val.true`,
    `_v_false := Val.false`,
    `_v_leaf := Val.leaf`,
    `_fix_fn := fix({s, x} => s(x))`,
    `_nat_add := Nat.add`,
    `_n3 := 3`,
    `_n4 := 4`,
    `_with_subst := with_subst`,
    `_on_val := Eval.on_val`,
    `_prune_ev := prune_ev`,
    `_mk_prim := mk_prim`,
    `_as_fn := as`,
    `_drive_type := drive_type`,
  ].join("\n") + "\n"
  const decls = parseProgram(src, resolve("_advance_ev_spec.disp"), {
    session: session as unknown as Session<Tree>,
  })
  const by = new Map(
    decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  return {
    advanceEv: by.get("_advance_ev")!,
    evFastConsts: by.get("_consts")!,
    eCheckBase: by.get("_e_base")!,
    valTreeEq: by.get("_v_teq")!,
    vDriveType: by.get("_v_drv")!,
    valAsApply: by.get("_v_as")!,
    valPrimApply: by.get("_v_prim")!,
    valShapeId: by.get("_v_sid")!,
    valTrue: by.get("_v_true")!,
    valFalse: by.get("_v_false")!,
    valLeaf: by.get("_v_leaf")!,
    fixFn: by.get("_fix_fn")!,
    natAdd: by.get("_nat_add")!,
    nat3: by.get("_n3")!,
    nat4: by.get("_n4")!,
    withSubst: by.get("_with_subst")!,
    onVal: by.get("_on_val")!,
    pruneEv: by.get("_prune_ev")!,
    mkPrim: by.get("_mk_prim")!,
    asFn: by.get("_as_fn")!,
    driveType: by.get("_drive_type")!,
  }
}

export interface AdvanceEvVerifyReport {
  casesChecked: number
  passed: number
  failures: { label: string; reason: string }[]
  wasmBytes: number
  instrCount: number
  avgJitNs: number
  eggRulesUsed: string[]
  prog: WFunc
}

/// 4-way differential verification of `wtAdvanceEv()` (or a custom candidate `WFunc`) against
/// live Disp `advance_ev`: checks pure Disp == graded Wasm == Cranelift JIT == V8 WebAssembly
/// across every pure transition and every yield boundary.
export async function verifyAdvanceEvMorphism(
  session: WasmEvalSession,
  opts: { prog?: WFunc; eggPolish?: boolean } = {},
): Promise<AdvanceEvVerifyReport> {
  const h = loadAdvanceEvHandles(session)
  const b = treeBuilder(session)

  let prog = opts.prog ?? wtAdvanceEv()
  let eggRulesUsed: string[] = []
  if (opts.eggPolish) {
    const rawH = buildWFunc(session, prog)
    const rep = session.wasmEgraphOptimize(rawH, {
      certifiedOnly: true,
      iterLimit: 20,
      nodeLimit: 12_000,
    })
    if (rep && rep.changed) {
      const opt = readWFunc(session, rep.progHandle)
      if (opt) {
        prog = opt
        eggRulesUsed = rep.rulesUsed
      }
    }
  }

  const progHandle = buildWFunc(session, prog)
  const wasmBytesArr = session.wasmEmitBytes(progHandle)
  if (!wasmBytesArr) throw new Error("verifyAdvanceEvMorphism: wasmEmitBytes failed")
  const v8 = await v8TreeModule(session, wasmBytesArr)

  // Val / Machine helpers matching `val.disp` and `machine.disp`
  const vConc = (x: number) => session.stem(x)
  const vStemV = (c: number) => b.pair(b.leaf, c)
  const vForkV = (l: number, r: number) => b.pair(session.stem(b.leaf), b.pair(l, r))
  const vSym = (k: string, v: number) => b.pair(b.pair(b.leaf, b.str(k)), v)
  const vUnk = (name: string) => vSym("U", b.str(name))
  const frTo = (arg: number) => b.pair(b.str("To"), arg)
  const frRes = (fn: number) => b.pair(b.str("Res"), fn)
  const frS = (fb: number, fx: number) => b.pair(b.str("S"), b.pair(fb, fx))
  const mRun = (f: number, x: number, st: number[] = []) =>
    b.pair(b.str("Run"), b.pair(b.pair(f, x), b.list(st)))
  const mDone = (v: number) => b.pair(b.str("Done"), v)
  const mDeliver = (v: number, st: number[] = []) =>
    b.pair(b.str("Deliver"), b.pair(v, b.list(st)))
  const mLazy = (v: number, st: number[] = []) =>
    b.pair(b.str("Lazy"), b.pair(v, b.list(st)))

  const u0 = vUnk("x0")
  const u1 = vUnk("x1")
  const eBase = h.eCheckBase
  const ePruned = session.apply(h.pruneEv, eBase)
  const eWithSubst = session.apply(session.apply(session.apply(h.withSubst, u0), h.valTrue), eBase)
  const idFn = session.fork(session.stem(session.fork(b.leaf, b.leaf)), b.leaf) // K I-like or leaf-stem
  const kTrue = vConc(session.fork(b.leaf, b.leaf)) // Conc(K(t))
  const hookedFn = vConc(session.fork(b.leaf, b.nat(7))) // Conc(K(7))
  const eWithHook = session.apply(session.apply(session.apply(h.onVal, hookedFn), idFn), eBase)
  const nonHookedFn = vConc(session.fork(b.leaf, b.nat(8)))

  // Build representative S-rule functions
  const sKBoth = vConc(session.fork(session.stem(session.fork(b.leaf, session.fork(b.leaf, b.nat(1)))), session.fork(b.leaf, b.nat(2))))
  const sKConst = vConc(session.fork(session.stem(session.fork(b.leaf, session.fork(b.leaf, b.nat(5)))), session.fork(b.leaf, b.leaf)))
  const sKGen = vConc(session.fork(session.stem(session.fork(b.leaf, b.nat(3))), b.leaf))
  const sKSymV = vForkV(vStemV(vForkV(h.valLeaf, u0)), vConc(b.leaf))
  const sDrive = vConc(session.fork(session.stem(h.driveType), session.fork(b.leaf, b.nat(1))))
  const sAs = vConc(session.apply(session.apply(h.asFn, b.leaf), b.leaf))
  const sPrim = vConc(session.apply(session.apply(session.apply(h.mkPrim, b.leaf), b.leaf), b.leaf))
  const symHeadFork = vForkV(u0, h.valLeaf)
  // Triage function: t(t(a, b), c)
  const triFn = vConc(session.fork(session.fork(b.nat(10), session.fork(b.leaf, b.nat(20))), session.fork(b.leaf, session.fork(b.leaf, b.nat(30)))))

  const cases: { label: string; E: number; fuel: number; m0: number }[] = [
    // Deliver & Settle
    { label: "deliver_done", E: eBase, fuel: 10, m0: mDeliver(h.valTrue, []) },
    { label: "deliver_to", E: eBase, fuel: 10, m0: mDeliver(vConc(b.leaf), [frTo(h.valFalse)]) },
    { label: "deliver_res", E: eBase, fuel: 10, m0: mDeliver(h.valFalse, [frRes(vConc(b.leaf))]) },
    { label: "deliver_s_k_fb", E: eBase, fuel: 10, m0: mDeliver(vConc(b.leaf), [frS(kTrue, u0)]) },
    { label: "deliver_s_k_v", E: eBase, fuel: 10, m0: mDeliver(kTrue, [frS(vConc(b.leaf), h.valFalse)]) },
    { label: "deliver_s_nonk_fork", E: eBase, fuel: 10, m0: mDeliver(vConc(session.fork(session.stem(b.leaf), b.leaf)), [frS(vConc(b.leaf), h.valFalse)]) },
    { label: "deliver_s_sym_lazy", E: eBase, fuel: 10, m0: mDeliver(u0, [frS(vConc(b.leaf), h.valFalse)]) },
    { label: "deliver_s_sym_has_res_yield", E: eWithSubst, fuel: 10, m0: mDeliver(u0, [frS(vConc(b.leaf), h.valFalse)]) },
    { label: "deliver_s_leaf_v", E: eBase, fuel: 10, m0: mDeliver(h.valLeaf, [frS(vConc(b.leaf), h.valFalse)]) },
    { label: "settle_conc_leaf", E: eBase, fuel: 10, m0: mRun(vConc(b.leaf), h.valFalse) },
    { label: "settle_conc_stem_conc", E: eBase, fuel: 10, m0: mRun(vConc(session.stem(b.nat(1))), h.valFalse) },
    { label: "settle_conc_stem_sym", E: eBase, fuel: 10, m0: mRun(vConc(session.stem(b.nat(1))), u0) },
    { label: "settle_stem_v", E: eBase, fuel: 10, m0: mRun(vStemV(u0), h.valFalse) },
    { label: "settle_sym_head_yield", E: eBase, fuel: 10, m0: mRun(u0, h.valFalse) },
    { label: "settle_sym_head_res_yield", E: eWithSubst, fuel: 10, m0: mRun(u0, h.valFalse) },
    { label: "already_done", E: eBase, fuel: 10, m0: mDone(h.valTrue) },
    { label: "already_lazy", E: eBase, fuel: 10, m0: mLazy(u0, [frS(vConc(b.leaf), u1)]) },

    // Pruned & Fuel 0
    { label: "pruned_settles_to_done", E: ePruned, fuel: 10, m0: mRun(vConc(b.leaf), h.valTrue) },
    { label: "pruned_stops_before_step", E: ePruned, fuel: 10, m0: mRun(kTrue, h.valFalse) },
    { label: "fuel_zero_stops", E: eBase, fuel: 0, m0: mRun(kTrue, h.valFalse) },

    // fn_map hook hit & miss
    { label: "fn_map_hit_yields", E: eWithHook, fuel: 10, m0: mRun(hookedFn, h.valFalse) },
    { label: "fn_map_miss_steps", E: eWithHook, fuel: 10, m0: mRun(nonHookedFn, h.valFalse) },

    // K, S, special S yields, SymHead, shape_id, triage
    { label: "k_rule_conc", E: eBase, fuel: 10, m0: mRun(kTrue, h.valFalse) },
    { label: "k_rule_sym_arg_with_res", E: eWithSubst, fuel: 10, m0: mRun(kTrue, u0) },
    { label: "s_k_both", E: eBase, fuel: 10, m0: mRun(sKBoth, h.valFalse) },
    { label: "s_k_const_v", E: eBase, fuel: 10, m0: mRun(sKConst, h.valFalse) },
    { label: "s_k_gen_pure", E: eBase, fuel: 10, m0: mRun(sKGen, h.valFalse) },
    { label: "s_k_gen_sym_has_res_yield", E: eWithSubst, fuel: 10, m0: mRun(sKGen, u0) },
    { label: "s_k_sym_v_yield", E: eBase, fuel: 10, m0: mRun(sKSymV, h.valFalse) },
    { label: "s_tree_eq_yield", E: eBase, fuel: 10, m0: mRun(h.valTreeEq, h.valTrue) },
    { label: "s_drive_type_yield", E: eBase, fuel: 10, m0: mRun(sDrive, h.valTrue) },
    { label: "s_as_apply_yield", E: eBase, fuel: 10, m0: mRun(sAs, h.valTrue) },
    { label: "s_prim_apply_yield", E: eBase, fuel: 10, m0: mRun(sPrim, h.valTrue) },
    { label: "s_fix_on_sym_yield", E: eBase, fuel: 10, m0: mRun(vConc(h.fixFn), u0) },
    { label: "s_fix_on_conc_steps", E: eBase, fuel: 3, m0: mRun(vConc(h.fixFn), h.valTrue) },
    { label: "sym_head_yield", E: eBase, fuel: 10, m0: mRun(symHeadFork, h.valTrue) },
    { label: "shape_id_conc", E: eBase, fuel: 10, m0: mRun(h.valShapeId, h.valFalse) },
    { label: "shape_id_sym_no_res", E: eBase, fuel: 10, m0: mRun(h.valShapeId, u0) },
    { label: "shape_id_sym_has_res_yield", E: eWithSubst, fuel: 10, m0: mRun(h.valShapeId, u0) },
    { label: "triage_leaf", E: eBase, fuel: 10, m0: mRun(triFn, h.valLeaf) },
    { label: "triage_stem", E: eBase, fuel: 10, m0: mRun(triFn, vConc(session.stem(b.nat(2)))) },
    { label: "triage_stem_v", E: eBase, fuel: 10, m0: mRun(triFn, vStemV(u0)) },
    { label: "triage_fork", E: eBase, fuel: 10, m0: mRun(triFn, vConc(b.pair(b.nat(1), b.nat(2)))) },
    { label: "triage_fork_v", E: eBase, fuel: 10, m0: mRun(triFn, vForkV(u0, u1)) },
    { label: "triage_sym_yield", E: eBase, fuel: 10, m0: mRun(triFn, u0) },

    // Multi-step real Disp computation inside Val-boxed Eval: Nat.add(3, 4) -> Conc(7)!
    { label: "multistep_nat_add_3_4", E: eBase, fuel: 500, m0: mRun(vConc(h.natAdd), vConc(h.nat3), [frTo(vConc(h.nat4))]) },
    { label: "multistep_nat_add_low_fuel", E: eBase, fuel: 12, m0: mRun(vConc(h.natAdd), vConc(h.nat3), [frTo(vConc(h.nat4))]) },
  ]

  const failures: { label: string; reason: string }[] = []
  let jitTotalNs = 0
  let jitSamples = 0

  for (const tc of cases) {
    const fuelH = b.nat(tc.fuel)
    const args = [tc.E, fuelH, tc.m0, h.evFastConsts]

    // 1. Pure Disp reference
    let dispRes = h.advanceEv
    for (const a of args) dispRes = session.apply(dispRes, a)

    // 2. Graded + Cranelift JIT
    const m = session.wasmMeasureTree(progHandle, args, [], 2_000_000, 10)
    if (!m || m.status !== "Done") {
      failures.push({ label: tc.label, reason: `wasmMeasureTree status=${m?.status ?? "null"}` })
      continue
    }
    if (!m.agree) {
      failures.push({ label: tc.label, reason: "graded != Cranelift JIT" })
      continue
    }
    if (!session.equal!(m.valueHandle, dispRes)) {
      failures.push({
        label: tc.label,
        reason: `wasm != disp\n  wasm=${session.dumpTernary(m.valueHandle).slice(0, 120)}\n  disp=${session.dumpTernary(dispRes).slice(0, 120)}`,
      })
      continue
    }
    if (m.jitNs != null && m.jitNs > 0) {
      jitTotalNs += m.jitNs
      jitSamples++
    }

    // 3. V8 WebAssembly.instantiate
    const vr = v8.run(args)
    if (vr.status !== "Done" || !session.equal!(vr.handle, dispRes)) {
      failures.push({ label: tc.label, reason: `v8 mismatch status=${vr.status}` })
    }
  }

  return {
    casesChecked: cases.length,
    passed: cases.length - failures.length,
    failures,
    wasmBytes: wasmBytesArr.length,
    instrCount: instrCount(prog),
    avgJitNs: jitSamples > 0 ? Math.round(jitTotalNs / jitSamples) : 0,
    eggRulesUsed,
    prog,
  }
}

/// Verify `wtAdvanceEv()` 4-way against live `base_steps.disp` and persist it into
/// `RefinementStore` keyed by `advance_ev`'s Merkle SHA-256 (`hashTreeHandle`).
export async function recordAdvanceEvToStore(
  store: RefinementStore,
  session: WasmEvalSession,
  opts: { eggPolish?: boolean } = {},
): Promise<{ view: StoredView<WFunc>; specHash: string; report: AdvanceEvVerifyReport }> {
  const h = loadAdvanceEvHandles(session)
  const specHash = hashTreeHandle(session, h.advanceEv)
  const report = await verifyAdvanceEvMorphism(session, { eggPolish: opts.eggPolish })
  if (report.failures.length > 0) {
    throw new Error(
      `recordAdvanceEvToStore: ${report.failures.length} differential failure(s): ` +
      report.failures.map(f => `${f.label}: ${f.reason}`).join("; "),
    )
  }
  const progHandle = buildWFunc(session, report.prog)
  const bytes = session.wasmEmitBytes(progHandle)
  const view = store.put<WFunc>({
    specName: "advance_ev",
    specHash,
    tier: 2,
    target: "wasm-0",
    arity: 4,
    code: report.prog,
    proof: {
      kind: "bounded-exhaustive",
      rulesUsed: report.eggRulesUsed.length > 0 ? report.eggRulesUsed : undefined,
      verifiedByKernelHash: store.kernelHash,
    },
    metrics: {
      jitNs: report.avgJitNs,
      wasmBytes: report.wasmBytes,
      instrCount: report.instrCount,
    },
    ...(bytes ? { wasmBytesB64: Buffer.from(bytes).toString("base64") } : {}),
  })
  return { view, specHash, report }
}

// CLI entrypoint: verify and persist `advance_ev` into `RefinementStore`.
if (process.argv[1]?.endsWith("kernel-opt.ts")) {
  const args = process.argv.slice(2)
  const storeArg = args.find(a => a.startsWith("--store="))
  const storeDir = storeArg ? resolve(storeArg.slice("--store=".length)) : DEFAULT_STORE_DIR
  const eggPolish = !args.includes("--no-egg")
  const session = wasmEvalBackend.createSession()
  try {
    const store = new RefinementStore(storeDir)
    const { view, specHash, report } = await recordAdvanceEvToStore(store, session, { eggPolish })
    console.log(
      `advance_ev verified 4-way (${report.passed}/${report.casesChecked} cases, ` +
      `${report.instrCount} ops, ${report.wasmBytes}B .wasm, ~${report.avgJitNs}ns/call` +
      `${report.eggRulesUsed.length > 0 ? `, egg=${report.eggRulesUsed.join(",")}` : ""})`,
    )
    console.log(`recorded view ${view.viewHash} for spec ${specHash.slice(0, 16)}... in ${store.dir}`)
  } finally {
    session.dispose()
  }
}
