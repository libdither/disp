// Milestone A1: Kernel-Certified L1 `Val.*` Primitives & Verified Link-Time Inliner (`inlineWTFunc`).
//
// Each L1 primitive in `lib/kernel/engine/val.disp` (5-25 ops, straight-line or 1-2 branches) is
// compiled to a `WTFunc` and formally kernel-certified against `Val.*` via `lib/wasm/proofs.disp`'s
// `certify_wt_spec1` / `certify_wt_spec2` (universal over all `x : Tree` / `x, y : Tree`).
//
// `inlineWTFunc` pastes any certified straight-line/branching callee into a caller with:
//   - alpha-renamed locals shifted above the caller's locals,
//   - zero-overhead initialization of callee extra locals to `TLeaf` (or `Const 0`),
//   - `Ret` rewritten to `Br(depth)` targeting an enclosing `Block`,
//   - optional `egg 0.11` (`certifiedOnly: true`) cross-boundary simplification.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Session } from "../../../src/eval/types.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { WasmEvalSession, WasmEgraphRule } from "../../../src/eval/wasm-eval.js"
import { W, buildWFunc, instrCount, readStr, readWFunc, type WFunc, type WInstr, type WModule } from "./ast.js"

const lg = W.lget
const ls = W.lset
const cn = (v: number) => W.const(v)
const eq = W.bin("Eq")

/// Bool in disp: true = TLeaf, false = TMkStem(TLeaf).
const wTrue: WInstr[] = [W.tleaf]
const wFalse: WInstr[] = [W.tleaf, W.tmkstem]
const wBoolFromWord = (cond: WInstr[]): WInstr[] => [...cond, W.if(wTrue, wFalse)]

export interface ValPrimitiveSpec {
  /// Name in `lib/kernel/engine/val.disp` (e.g. `Val.stem`)
  name: string
  arity: 1 | 2
  /// Sufficient fuel bound for universal kernel certification (`certify_wt_spec{1,2}`)
  fuel: number
  prog: WFunc
}

/// All 16 L1 Val primitives from `lib/kernel/engine/val.disp` as clean `WTFunc`s.
export const VAL_L1_PRIMITIVES: readonly ValPrimitiveSpec[] = [
  {
    name: "Val.conc",
    arity: 1,
    fuel: 4,
    prog: W.tfunc(1, 0, 0, [lg(0), W.tmkstem]),
  },
  {
    name: "Val.is_conc",
    arity: 1,
    fuel: 10,
    prog: W.tfunc(1, 0, 0, wBoolFromWord([lg(0), W.ttag, cn(1), eq])),
  },
  {
    name: "Val.conc_val",
    arity: 1,
    fuel: 4,
    prog: W.tfunc(1, 0, 0, [lg(0), W.tchild0]),
  },
  {
    name: "Val.to_raw",
    arity: 1,
    fuel: 12,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if([lg(0), W.tchild0], [lg(0)]),
    ]),
  },
  {
    name: "Val.stem",
    arity: 1,
    fuel: 14,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if([lg(0), W.tmkstem], [W.tleaf, lg(0), W.tmkfork]),
    ]),
  },
  {
    name: "Val.is_stem_v",
    arity: 1,
    fuel: 16,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(2), eq,
      W.if(wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(0), eq]), wFalse),
    ]),
  },
  {
    name: "Val.is_fork_v",
    arity: 1,
    fuel: 16,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(2), eq,
      W.if(wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(1), eq]), wFalse),
    ]),
  },
  {
    name: "Val.is_sym",
    arity: 1,
    fuel: 16,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(2), eq,
      W.if(wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(2), eq]), wFalse),
    ]),
  },
  {
    name: "Val.fork",
    arity: 2,
    fuel: 24,
    prog: W.tfunc(2, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if(
        [
          lg(1), W.ttag, cn(1), eq,
          W.if(
            [lg(0), W.tchild0, lg(1), W.tchild0, W.tmkfork, W.tmkstem],
            [W.tleaf, W.tmkstem, lg(0), lg(1), W.tmkfork, W.tmkfork],
          ),
        ],
        [W.tleaf, W.tmkstem, lg(0), lg(1), W.tmkfork, W.tmkfork],
      ),
    ]),
  },
  {
    name: "Val.is_leaf",
    arity: 1,
    fuel: 16,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if(wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(0), eq]), wFalse),
    ]),
  },
  {
    name: "Val.is_stem",
    arity: 1,
    fuel: 22,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if(
        wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(1), eq]),
        [
          lg(0), W.ttag, cn(2), eq,
          W.if(wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(0), eq]), wFalse),
        ],
      ),
    ]),
  },
  {
    name: "Val.is_fork",
    arity: 1,
    fuel: 22,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if(
        wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(2), eq]),
        [
          lg(0), W.ttag, cn(2), eq,
          W.if(wBoolFromWord([lg(0), W.tchild0, W.ttag, cn(1), eq]), wFalse),
        ],
      ),
    ]),
  },
  {
    name: "Val.left",
    arity: 1,
    fuel: 14,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if([lg(0), W.tchild0, W.tchild0, W.tmkstem], [lg(0), W.tchild1, W.tchild0]),
    ]),
  },
  {
    name: "Val.right",
    arity: 1,
    fuel: 36,
    // Matches `pair_snd(p) = triage(t, c => c, (_, r) => r, p)` on ALL trees (including stems)!
    prog: W.tfunc(1, 1, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if(
        [
          lg(0), W.tchild0, ls(1),
          lg(1), W.ttag, cn(1), eq,
          W.if([lg(1), W.tchild0], [lg(1), W.tchild1]),
          W.tmkstem,
        ],
        [
          lg(0), W.ttag, cn(1), eq,
          W.if([lg(0), W.tchild0], [lg(0), W.tchild1]),
          ls(1),
          lg(1), W.ttag, cn(1), eq,
          W.if([lg(1), W.tchild0], [lg(1), W.tchild1]),
        ],
      ),
    ]),
  },
  {
    name: "Val.child",
    arity: 1,
    fuel: 14,
    prog: W.tfunc(1, 0, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if([lg(0), W.tchild0, W.tchild0, W.tmkstem], [lg(0), W.tchild1]),
    ]),
  },
  {
    name: "Val.k_shaped",
    arity: 1,
    fuel: 32,
    prog: W.tfunc(1, 1, 0, [
      lg(0), W.ttag, cn(1), eq,
      W.if(
        [
          lg(0), W.tchild0, W.ltee(1), W.ttag, cn(2), eq,
          W.if(wBoolFromWord([lg(1), W.tchild0, W.ttag, cn(0), eq]), wFalse),
        ],
        [
          lg(0), W.ttag, cn(2), eq,
          W.if(
            [
              lg(0), W.tchild0, W.ttag, cn(1), eq,
              W.if(
                [
                  lg(0), W.tchild1, W.tchild0, W.ltee(1), W.ttag, cn(1), eq,
                  W.if(wBoolFromWord([lg(1), W.tchild0, W.ttag, cn(0), eq]), wFalse),
                ],
                wFalse,
              ),
            ],
            wFalse,
          ),
        ],
      ),
    ]),
  },
]

export interface ValCertEntry {
  name: string
  arity: 1 | 2
  certified: boolean
  ops: number
  ms: number
  reason?: string
  specHandle: number
  prog: WFunc
}

/// Formally kernel-certify every L1 `Val.*` primitive in `specs` against live `lib/kernel/engine/val.disp`
/// using `lib/wasm/proofs.disp`'s `certify_wt_spec1` / `certify_wt_spec2` (universal over `Tree`).
export function certifyValPrimitives(
  session: WasmEvalSession,
  specs: readonly ValPrimitiveSpec[] = VAL_L1_PRIMITIVES,
): ValCertEntry[] {
  const bindings = specs.map((s, idx) => `_spec_${idx} := ${s.name}`).join("\n")
  const boot = parseProgram(
    [
      `open use "lib/kernel/prelude.disp"`,
      `open use "lib/wasm/proofs.disp"`,
      `_c1 := certify_wt_spec1`,
      `_c2 := certify_wt_spec2`,
      `_yes := YES`,
      bindings,
    ].join("\n") + "\n",
    resolve("cert_val_l1.disp"),
    { session: session as unknown as Session<Tree> },
  )
  const by = new Map(
    boot.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  const c1 = by.get("_c1")!
  const c2 = by.get("_c2")!
  const yesH = by.get("_yes")!

  const nat = (n: number): number => {
    let h = session.leaf()
    for (let i = 0; i < n; i++) h = session.fork(session.leaf(), h)
    return h
  }

  return specs.map((spec, idx) => {
    const t0 = performance.now()
    const specHandle = by.get(`_spec_${idx}`)!
    const progHandle = buildWFunc(session, spec.prog)
    const certFn = spec.arity === 1 ? c1 : c2
    const verdict = session.apply(session.apply(session.apply(certFn, progHandle), specHandle), nat(spec.fuel))
    const ok = session.equal!(verdict, yesH)
    return {
      name: spec.name,
      arity: spec.arity,
      certified: ok,
      ops: instrCount(spec.prog),
      ms: performance.now() - t0,
      ...(ok ? {} : { reason: readStr(session, verdict) ?? "kernel rejected" }),
      specHandle,
      prog: spec.prog,
    }
  })
}

// ---- Verified Link-Time Inliner (`inlineWTFunc`)

function hasEarlyReturn(body: readonly WInstr[], labelDepth = 0): boolean {
  for (const ins of body) {
    if (ins.op === "Ret") return true
    if ((ins.op === "Br" || ins.op === "BrIf") && ins.depth >= labelDepth) return true
    if (ins.op === "Block" || ins.op === "Loop") {
      if (hasEarlyReturn(ins.body, labelDepth + 1)) return true
    } else if (ins.op === "If") {
      if (hasEarlyReturn(ins.then, labelDepth + 1) || hasEarlyReturn(ins.else, labelDepth + 1)) return true
    }
  }
  return false
}

function alphaRenameCallee(body: readonly WInstr[], localOffset: number, labelDepth: number, wrapBlock: boolean): WInstr[] {
  const out: WInstr[] = []
  for (const ins of body) {
    switch (ins.op) {
      case "LGet": out.push(W.lget(ins.i + localOffset)); break
      case "LSet": out.push(W.lset(ins.i + localOffset)); break
      case "LTee": out.push(W.ltee(ins.i + localOffset)); break
      case "Ret":
        out.push(wrapBlock ? W.br(labelDepth) : W.ret)
        break
      case "Br":
        out.push(wrapBlock && ins.depth >= labelDepth ? W.br(labelDepth) : W.br(ins.depth))
        break
      case "BrIf":
        out.push(wrapBlock && ins.depth >= labelDepth ? W.brIf(labelDepth) : W.brIf(ins.depth))
        break
      case "Block":
        out.push(W.block(alphaRenameCallee(ins.body, localOffset, labelDepth + 1, wrapBlock)))
        break
      case "Loop":
        out.push(W.loop(alphaRenameCallee(ins.body, localOffset, labelDepth + 1, wrapBlock)))
        break
      case "If":
        out.push(W.if(
          alphaRenameCallee(ins.then, localOffset, labelDepth + 1, wrapBlock),
          alphaRenameCallee(ins.else, localOffset, labelDepth + 1, wrapBlock),
        ))
        break
      default:
        out.push(ins)
    }
  }
  return out
}

/// Produce an inline instruction sequence that consumes `callee.arity` stack values (arg 0 deepest,
/// arg `arity-1` on top), runs `callee` in fresh locals starting at `baseLocal`, and leaves `callee`'s
/// result on top of the stack. Returns `{ instrs, localsUsed }`.
export function emitInlinedCall(callee: WFunc, baseLocal: number): { instrs: WInstr[]; localsUsed: number } {
  const totalCalleeLocals = callee.arity + callee.numLocals
  const instrs: WInstr[] = []
  // Pop arguments in reverse order so arg 0 lands in `baseLocal + 0`
  for (let i = callee.arity - 1; i >= 0; i--) {
    instrs.push(ls(baseLocal + i))
  }
  // Initialize callee's declared extra locals to default pad (`TLeaf` for WTFunc, `0` for WFunc)
  const pad: WInstr = callee.isTree ? W.tleaf : W.const(0)
  for (let i = 0; i < callee.numLocals; i++) {
    instrs.push(pad, ls(baseLocal + callee.arity + i))
  }
  const needsBlock = hasEarlyReturn(callee.body, 0)
  const renamed = alphaRenameCallee(callee.body, baseLocal, 0, needsBlock)
  if (needsBlock) instrs.push(W.block(renamed))
  else instrs.push(...renamed)
  return { instrs, localsUsed: totalCalleeLocals }
}

/// Build a composed `WTFunc` by piping `argSetup` (which pushes `callee.arity` args) directly into
/// an inlined `callee`, and optionally simplifying the result with `egg 0.11` (`certifiedOnly: true`).
export function composeAndInline(
  callerArity: number,
  callerNumLocals: number,
  callerBodyBuilder: (inline: (callee: WFunc) => WInstr[]) => WInstr[],
  opts: {
    isTree?: boolean
    memWords?: number
    session?: WasmEvalSession
    extraRules?: WasmEgraphRule[]
  } = {},
): { func: WFunc; opsBeforeEgg: number; opsAfterEgg: number; rulesUsed: string[] } {
  let nextLocal = callerArity + callerNumLocals
  const inline = (callee: WFunc): WInstr[] => {
    const { instrs, localsUsed } = emitInlinedCall(callee, nextLocal)
    nextLocal += localsUsed
    return instrs
  }
  const body = callerBodyBuilder(inline)
  const rawFn: WFunc = {
    arity: callerArity,
    numLocals: nextLocal - callerArity,
    memWords: opts.memWords ?? 0,
    body,
    isTree: opts.isTree ?? true,
  }
  const opsBeforeEgg = instrCount(rawFn)
  if (!opts.session) {
    return { func: rawFn, opsBeforeEgg, opsAfterEgg: opsBeforeEgg, rulesUsed: [] }
  }
  const h = buildWFunc(opts.session, rawFn)
  const rep = opts.session.wasmEgraphOptimize(h, {
    certifiedOnly: true,
    iterLimit: 25,
    nodeLimit: 8_000,
    extraRules: opts.extraRules,
  })
  if (rep && rep.changed) {
    const optFn = readWFunc(opts.session, rep.progHandle)
    if (optFn) {
      return {
        func: optFn,
        opsBeforeEgg,
        opsAfterEgg: instrCount(optFn),
        rulesUsed: rep.rulesUsed,
      }
    }
  }
  return { func: rawFn, opsBeforeEgg, opsAfterEgg: opsBeforeEgg, rulesUsed: [] }
}

/// Inline every non-recursive `WCall(idx)` where `idx` is in `inlineIndices` into all remaining
/// functions of `mod`, rewriting surviving `WCall` indices and returning the compacted `WModule`.
export function inlineModuleHelpers(mod: WModule, inlineIndices: ReadonlySet<number>): WModule {
  const remap = new Map<number, number>()
  let nextIdx = 0
  for (let i = 0; i < mod.fns.length; i++) {
    if (!inlineIndices.has(i)) remap.set(i, nextIdx++)
  }
  const newFns: WFunc[] = []
  for (let i = 0; i < mod.fns.length; i++) {
    if (inlineIndices.has(i)) continue
    const fn = mod.fns[i]
    let nextLocal = fn.arity + fn.numLocals
    const rewrite = (body: WInstr[]): WInstr[] => {
      const out: WInstr[] = []
      for (const ins of body) {
        if (ins.op === "Call") {
          if (inlineIndices.has(ins.idx)) {
            const { instrs, localsUsed } = emitInlinedCall(mod.fns[ins.idx], nextLocal)
            nextLocal += localsUsed
            out.push(...instrs)
          } else {
            out.push(W.call(remap.get(ins.idx) ?? ins.idx))
          }
        } else if (ins.op === "Block") {
          out.push(W.block(rewrite(ins.body)))
        } else if (ins.op === "Loop") {
          out.push(W.loop(rewrite(ins.body)))
        } else if (ins.op === "If") {
          out.push(W.if(rewrite(ins.then), rewrite(ins.else)))
        } else {
          out.push(ins)
        }
      }
      return out
    }
    const newBody = rewrite(fn.body)
    newFns.push({
      ...fn,
      numLocals: nextLocal - fn.arity,
      body: newBody,
    })
  }
  return {
    fns: newFns,
    entry: remap.get(mod.entry) ?? 0,
    isTree: mod.isTree,
  }
}
