/// Bridge between disp-native `Score` / `Scorer` (`lib/search/scorer.disp`; a tower is a `List(Scorer)`) and Bridge 4's
/// external searchers (`EggWorker`, `EnumLibraryWorker`, `ClaudeWorker`, `Archive`).
///
/// Any disp function `L : Tree -> Option(Nat)` (combining a callable type `T(x) : Bool` and a
/// graded cost function) can be wrapped directly as a `TowerLevel` so external TS/Rust searchers
/// optimize first-class inspectable disp `Loss` handles rather than opaque TS callbacks.
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { buildWFunc, readStr, treeBuilder, type WFunc } from "./ast.js"
import { errScore, okScore, type Score, type TowerLevel } from "./score.js"
import type { ProblemView } from "./workers.js"

/// Decode a Peano `Nat` handle (`leaf` = 0, `fork(leaf, n)` = succ n) into a JS number.
export function readDispNat(session: WasmEvalSession, h: number): number | null {
  let n = 0
  let cur = h
  for (let guard = 0; guard < 1_000_000; guard++) {
    const c = session.classify!(cur)
    if (c.tag === "leaf") return n
    if (c.tag !== "fork") return null
    n++
    cur = c.right
  }
  return null
}

/// Decode a disp `Score := Option(Nat)` handle (`pair("Some", nat)` → number, `pair("None", t)` → null/+∞).
export function readDispScore(session: WasmEvalSession, h: number): Score {
  const c = session.classify!(h)
  if (c.tag !== "fork") return null
  const tag = readStr(session, c.left)
  if (tag !== "Some") return null
  return readDispNat(session, c.right)
}

/// Encode a JS `Score` (`number | null`) into disp `Option(Nat)` (`pair("Some", nat)` or `pair("None", t)`).
export function encodeDispScore(session: WasmEvalSession, s: Score): number {
  const b = treeBuilder(session)
  if (s === null) return b.pair(b.str("None"), b.leaf)
  return b.pair(b.str("Some"), b.nat(Math.max(0, Math.round(s))))
}

/// Unpack a disp `List(Tree)` handle into an array of element handles.
export function readDispList(session: WasmEvalSession, listHandle: number): number[] {
  const out: number[] = []
  let cur = listHandle
  for (let guard = 0; guard < 10_000; guard++) {
    const c = session.classify!(cur)
    if (c.tag === "leaf") break
    if (c.tag !== "fork") break
    out.push(c.left)
    cur = c.right
  }
  return out
}

/// Wrap any disp `Loss := Tree -> Option(Nat)` handle as a Bridge 4 `TowerLevel<WFunc>`.
/// Evaluating a candidate builds its Wasm-0/1 tree and runs `session.apply(lossHandle, progHandle)`
/// directly in disp (using `wasm-eval`'s native `wasm_exec` intercept when `lossHandle` grades code).
export function wrapDispLoss(
  session: WasmEvalSession,
  name: string,
  lossHandle: number,
  exactLowerBound = true,
): TowerLevel<WFunc> {
  return {
    name,
    exactLowerBound,
    async evaluate(fn: WFunc) {
      const progHandle = buildWFunc(session, fn)
      const out = session.apply(lossHandle, progHandle)
      const sc = readDispScore(session, out)
      if (sc === null) {
        return errScore(name, "counterexample", `disp Loss ${name} returned None (+∞)`)
      }
      return okScore(sc, name)
    },
  }
}

/// Unpack a disp `Tower := List(Loss)` handle into Bridge 4 `TowerLevel<WFunc>[]` (cheapest-first).
export function wrapDispTower(
  session: WasmEvalSession,
  towerHandle: number,
  levelNames?: string[],
): TowerLevel<WFunc>[] {
  const handles = readDispList(session, towerHandle)
  return handles.map((h, i) => wrapDispLoss(session, levelNames?.[i] ?? `disp-L${i}`, h, true))
}

/// Build a Bridge 4 `ProblemView` backed entirely by a disp-native `Tower` handle.
export function buildDispTowerProblem(
  session: WasmEvalSession,
  opts: {
    name: string
    arity: number
    isTree: boolean
    dispSource: string
    towerHandle: number
    levelNames?: string[]
    baselineScore?: Score
    weight?: number
    typeSig?: string
  },
): ProblemView {
  return {
    name: opts.name,
    arity: opts.arity,
    isTree: opts.isTree,
    dispSource: opts.dispSource,
    typeSig: opts.typeSig,
    tower: wrapDispTower(session, opts.towerHandle, opts.levelNames),
    baselineScore: opts.baselineScore ?? null,
    weight: opts.weight ?? 1,
  }
}
