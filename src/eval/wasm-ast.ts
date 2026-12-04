// Pure-data Wasm-0/1 AST types and Session tree encoder (matches lib/wasm/isa.disp and
// evaluators/wasm-eval/crate/src/wasm/decode.rs). Lives in src/eval/ so src/run.ts and
// src/opt/store.ts never depend on evaluators/.

import type { Session } from "./types.js"

export const U64_MAX = (1n << 64n) - 1n

export const BIN_OPS = ["Add", "Sub", "Mul", "DivU", "RemU", "And", "Or", "Xor", "Shl", "ShrU", "Eq", "LtU", "LeU"] as const
export type BinOp = (typeof BIN_OPS)[number]
export const CMP_OPS: readonly BinOp[] = ["Eq", "LtU", "LeU"]
export const isCmp = (op: BinOp): boolean => CMP_OPS.includes(op)

export const TREE_OPS = ["TLeaf", "TTag", "TChild0", "TChild1", "TMkStem", "TMkFork", "TEq", "TApply"] as const
export type TreeOp = (typeof TREE_OPS)[number]
export const isTreeOp = (op: string): op is TreeOp => (TREE_OPS as readonly string[]).includes(op)

export type WInstr =
  | { op: "Const"; v: bigint }
  | { op: "TConst"; ternary: string }
  | { op: "LGet" | "LSet" | "LTee"; i: number }
  | { op: "Drop" | "Ret" | "Trap" }
  | { op: BinOp }
  | { op: TreeOp }
  | { op: "Load" | "Store"; off: number }
  | { op: "Block" | "Loop"; body: WInstr[] }
  | { op: "If"; then: WInstr[]; else: WInstr[] }
  | { op: "Br" | "BrIf"; depth: number }
  | { op: "Call"; idx: number }

export interface WFunc {
  arity: number
  numLocals: number
  memWords: number
  body: WInstr[]
  isTree?: boolean
}

export interface WModule {
  fns: WFunc[]
  entry: number
  isTree?: boolean
}

export function isWFunc(code: unknown): code is WFunc {
  return typeof code === "object" && code !== null && "body" in code && Array.isArray((code as WFunc).body)
}

export function isWModule(code: unknown): code is WModule {
  return typeof code === "object" && code !== null && "fns" in code && Array.isArray((code as WModule).fns)
}

/// Encode a `WFunc` or `WModule` directly into a Session's arena (same tree as lib/wasm/isa.disp).
export function encodeWasmProgram<H>(s: Session<H>, prog: WFunc | WModule): H {
  const leaf = s.leaf()
  const nats: H[] = [leaf]
  const nat = (n: number): H => {
    while (nats.length <= n) nats.push(s.fork(leaf, nats[nats.length - 1]))
    return nats[n]
  }
  const list = (xs: H[]): H => {
    let h = leaf
    for (let i = xs.length - 1; i >= 0; i--) h = s.fork(xs[i], h)
    return h
  }
  const strs = new Map<string, H>()
  const str = (text: string): H => {
    let h = strs.get(text)
    if (h === undefined) {
      h = list([...text].map(c => nat(c.codePointAt(0)!)))
      strs.set(text, h)
    }
    return h
  }
  const zeros: H[] = []
  let z = s.stem(leaf)
  zeros.push(z)
  for (let k = 1; k <= 6; k++) zeros.push((z = s.fork(z, z)))
  const u64 = (v: bigint): H => {
    const go = (x: bigint, k: number): H => {
      if (x === 0n) return zeros[k]
      if (k === 0) return leaf
      const half = 1n << BigInt(1 << (k - 1))
      return s.fork(go(x & (half - 1n), k - 1), go(x >> BigInt(1 << (k - 1)), k - 1))
    }
    return go(BigInt.asUintN(64, v), 6)
  }
  const parseTernary = (t: string): H => {
    const stack: H[] = []
    for (let i = t.length - 1; i >= 0; i--) {
      const ch = t[i]
      if (ch === "0") stack.push(leaf)
      else if (ch === "1") {
        if (stack.length < 1) throw new Error(`encodeWasmProgram: ternary underflow at ${i}`)
        stack.push(s.stem(stack.pop()!))
      } else if (ch === "2") {
        if (stack.length < 2) throw new Error(`encodeWasmProgram: ternary underflow at ${i}`)
        const l = stack.pop()!
        const r = stack.pop()!
        stack.push(s.fork(l, r))
      } else {
        throw new Error(`encodeWasmProgram: bad ternary char '${ch}' at ${i}`)
      }
    }
    if (stack.length !== 1) throw new Error(`encodeWasmProgram: malformed ternary (stack=${stack.length})`)
    return stack[0]
  }
  const instr = (i: WInstr): H => {
    const tag = str(i.op)
    switch (i.op) {
      case "Const": return s.fork(tag, u64(i.v))
      case "TConst": return s.fork(tag, parseTernary(i.ternary))
      case "LGet": case "LSet": case "LTee": return s.fork(tag, nat(i.i))
      case "Load": case "Store": return s.fork(tag, nat(i.off))
      case "Br": case "BrIf": return s.fork(tag, nat(i.depth))
      case "Call": return s.fork(tag, nat(i.idx))
      case "Block": case "Loop": return s.fork(tag, body(i.body))
      case "If": return s.fork(tag, s.fork(body(i.then), body(i.else)))
      default: return s.fork(tag, leaf)
    }
  }
  const body = (b: WInstr[]): H => list(b.map(instr))
  const func = (fn: WFunc): H => {
    const sizes = s.fork(nat(fn.arity), nat(fn.numLocals))
    return s.fork(str(fn.isTree ? "WTFunc" : "WFunc"), s.fork(sizes, s.fork(nat(fn.memWords), body(fn.body))))
  }
  if (isWModule(prog)) {
    return s.fork(str(prog.isTree ? "WTModule" : "WModule"), s.fork(list(prog.fns.map(func)), nat(prog.entry)))
  }
  return func(prog)
}
