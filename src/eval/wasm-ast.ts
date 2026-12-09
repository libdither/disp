// Pure-data Wasm-0/1 AST types and Session tree encoder (matches lib/wasm/isa.disp and
// evaluators/wasm-eval/crate/src/wasm/decode.rs). Lives in src/eval/ so src/run.ts and
// src/opt/store.ts never depend on evaluators/.

import type { Session } from "./types.js"

export const U64_MAX = (1n << 64n) - 1n

export const BIN_OPS = ["Add", "Sub", "Mul", "DivU", "RemU", "And", "Or", "Xor", "Shl", "ShrU", "Eq", "LtU", "LeU"] as const
export type BinOp = (typeof BIN_OPS)[number]
export const SIGNED_BIN_OPS = ["DivS", "RemS", "ShrS", "LtS", "LeS"] as const
export type SignedBinOp = (typeof SIGNED_BIN_OPS)[number]
export const F64_BIN_OPS = ["FAdd", "FSub", "FMul", "FDiv", "FMin", "FMax", "FEq", "FLt", "FLe"] as const
export type F64BinOp = (typeof F64_BIN_OPS)[number]
export const UNARY_OPS = ["FSqrt", "FAbs", "FNeg", "FFloor", "FConvertU", "FConvertS", "FTruncU", "FTruncS"] as const
export type UnaryOp = (typeof UNARY_OPS)[number]
export const VBIN_OPS = [
  "VF64Add", "VF64Sub", "VF64Mul", "VF64Div", "VF64Min", "VF64Max", "VF64Eq", "VF64Lt", "VF64Le",
  "VI64Add", "VI64Sub", "VI32Add", "VI32Sub", "VAnd", "VOr", "VXor", "VI8Swizzle",
] as const
export type VBinOp = (typeof VBIN_OPS)[number]
export const VUN_OPS = ["VF64Sqrt", "VF64Abs", "VF64Neg", "VNot"] as const
export type VUnOp = (typeof VUN_OPS)[number]
export type AnyBinOp = BinOp | SignedBinOp | F64BinOp
export const CMP_OPS: readonly BinOp[] = ["Eq", "LtU", "LeU"]
export const isCmp = (op: BinOp): boolean => CMP_OPS.includes(op)

const f64Buf = new ArrayBuffer(8)
const f64View = new Float64Array(f64Buf)
const u64View = new BigUint64Array(f64Buf)
/// Bit-encode an IEEE-754 `f64` number into its unsigned 64-bit word pattern.
export function f64ToBits(x: number): bigint {
  f64View[0] = x
  return u64View[0]!
}
/// Bit-decode an unsigned 64-bit word pattern back into an IEEE-754 `f64`.
export function bitsToF64(bits: bigint): number {
  u64View[0] = BigInt.asUintN(64, bits)
  return f64View[0]!
}

export const TREE_OPS = ["TLeaf", "TTag", "TChild0", "TChild1", "TMkStem", "TMkFork", "TEq", "TApply"] as const
export type TreeOp = (typeof TREE_OPS)[number]
export const isTreeOp = (op: string): op is TreeOp => (TREE_OPS as readonly string[]).includes(op)

/// Compact DAG-preserving tree constant node: `0` = leaf, `[1, childIdx]` = stem, `[2, leftIdx, rightIdx]` = fork.
/// Topologically ordered so the root is always the last entry (`dag[dag.length - 1]`).
export type TreeDagNode = 0 | [1, number] | [2, number, number]

export interface TreeConstPayload {
  ternary?: string
  dag?: TreeDagNode[]
}

export type AtomicRmwOp = "AtomicAdd" | "AtomicSub" | "AtomicAnd" | "AtomicOr" | "AtomicXor" | "AtomicXchg"

export type WInstr =
  | { op: "Const"; v: bigint }
  | { op: "TConst"; ternary?: string; dag?: TreeDagNode[] }
  | { op: "LGet" | "LSet" | "LTee"; i: number }
  | { op: "Drop" | "Ret" | "Trap" | "AtomicFence" }
  | { op: AnyBinOp }
  | { op: UnaryOp }
  | { op: TreeOp }
  | { op: "Load" | "Store" | "Load8U" | "Store8" | "AtomicLoad" | "AtomicStore" | "AtomicCmpxchg" | AtomicRmwOp; off: number }
  | { op: "VLoad" | "VStore"; reg: number; off: number }
  | { op: "VSplatF64" | "VSplatI64" | "VBitmaskI64" | "VBitmaskI8"; reg: number }
  | { op: "VExtractF64" | "VReplaceF64" | "VExtractI64" | "VReplaceI64"; reg: number; lane: 0 | 1 }
  | { op: VBinOp; dst: number; a: number; b: number }
  | { op: VUnOp; dst: number; src: number }
  | { op: "Block" | "Loop"; body: WInstr[] }
  | { op: "If"; then: WInstr[]; else: WInstr[] }
  | { op: "Br" | "BrIf"; depth: number }
  | { op: "Call"; idx: number }

/// Serialize a tree handle `root` in $O(|\text{DAG}|)$ time without unsharing. Emits human-readable
/// `ternary` when the unshared string is at most `maxTernaryChars`, otherwise emits a compact `dag`.
export function dumpTreeDag<H>(
  s: Pick<Session<H>, "classify">,
  root: H,
  maxTernaryChars = 256,
): TreeConstPayload {
  const classify = s.classify
  if (!classify) throw new Error("dumpTreeDag: session does not implement classify()")
  const seen = new Map<H, number>()
  const dag: TreeDagNode[] = []
  const ternLen: number[] = []
  const cap = maxTernaryChars + 1

  type Frame = { h: H; stage: 0 | 1; tag?: 1 | 2; a?: H; l?: H; r?: H }
  const stack: Frame[] = [{ h: root, stage: 0 }]
  while (stack.length > 0) {
    const top = stack[stack.length - 1]
    if (seen.has(top.h)) {
      stack.pop()
      continue
    }
    if (top.stage === 0) {
      const c = classify.call(s, top.h)
      if (c.tag === "leaf") {
        seen.set(top.h, dag.length)
        dag.push(0)
        ternLen.push(1)
        stack.pop()
      } else if (c.tag === "stem") {
        top.stage = 1
        top.tag = 1
        top.a = c.child
        if (!seen.has(c.child)) stack.push({ h: c.child, stage: 0 })
      } else {
        top.stage = 1
        top.tag = 2
        top.l = c.left
        top.r = c.right
        if (!seen.has(c.right)) stack.push({ h: c.right, stage: 0 })
        if (!seen.has(c.left)) stack.push({ h: c.left, stage: 0 })
      }
    } else {
      stack.pop()
      if (seen.has(top.h)) continue
      if (top.tag === 1) {
        const ai = seen.get(top.a!)!
        seen.set(top.h, dag.length)
        dag.push([1, ai])
        ternLen.push(Math.min(cap, 1 + ternLen[ai]))
      } else {
        const li = seen.get(top.l!)!
        const ri = seen.get(top.r!)!
        seen.set(top.h, dag.length)
        dag.push([2, li, ri])
        ternLen.push(Math.min(cap, 1 + ternLen[li] + ternLen[ri]))
      }
    }
  }

  const rootIdx = seen.get(root)!
  if (ternLen[rootIdx] <= maxTernaryChars) {
    const out: string[] = []
    const emit = (idx: number) => {
      const n = dag[idx]
      if (n === 0) out.push("0")
      else if (n[0] === 1) { out.push("1"); emit(n[1]) }
      else { out.push("2"); emit(n[1]); emit(n[2]) }
    }
    emit(rootIdx)
    return { ternary: out.join("") }
  }
  return { dag }
}

/// Reconstruct a tree constant (`ternary` or `dag`) in `s` in $O(|\text{DAG}|)$ time, preserving sharing.
export function loadTreeDag<H>(
  s: Pick<Session<H>, "leaf" | "stem" | "fork">,
  c: TreeConstPayload,
  leafHandle?: H,
): H {
  const leaf = leafHandle ?? s.leaf()
  if (c.dag && c.dag.length > 0) {
    const nodes: H[] = new Array(c.dag.length)
    for (let i = 0; i < c.dag.length; i++) {
      const n = c.dag[i]
      if (n === 0) nodes[i] = leaf
      else if (n[0] === 1) nodes[i] = s.stem(nodes[n[1]])
      else nodes[i] = s.fork(nodes[n[1]], nodes[n[2]])
    }
    return nodes[nodes.length - 1]
  }
  const t = c.ternary ?? "0"
  const stack: H[] = []
  for (let i = t.length - 1; i >= 0; i--) {
    const ch = t[i]
    if (ch === "0") stack.push(leaf)
    else if (ch === "1") {
      if (stack.length < 1) throw new Error(`loadTreeDag: ternary underflow at ${i}`)
      stack.push(s.stem(stack.pop()!))
    } else if (ch === "2") {
      if (stack.length < 2) throw new Error(`loadTreeDag: ternary underflow at ${i}`)
      const l = stack.pop()!
      const r = stack.pop()!
      stack.push(s.fork(l, r))
    } else {
      throw new Error(`loadTreeDag: bad ternary char '${ch}' at ${i}`)
    }
  }
  if (stack.length !== 1) throw new Error(`loadTreeDag: malformed ternary (stack=${stack.length})`)
  return stack[0]
}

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
  const instr = (i: WInstr): H => {
    const tag = str(i.op)
    switch (i.op) {
      case "Const": return s.fork(tag, u64(i.v))
      case "TConst": return s.fork(tag, loadTreeDag(s, i, leaf))
      case "LGet": case "LSet": case "LTee": return s.fork(tag, nat(i.i))
      case "Load": case "Store": case "Load8U": case "Store8":
      case "AtomicLoad": case "AtomicStore": case "AtomicCmpxchg":
      case "AtomicAdd": case "AtomicSub": case "AtomicAnd": case "AtomicOr": case "AtomicXor": case "AtomicXchg":
        return s.fork(tag, nat(i.off))
      case "VLoad": case "VStore": return s.fork(tag, s.fork(nat(i.reg), nat(i.off)))
      case "VSplatF64": case "VSplatI64": case "VBitmaskI64": case "VBitmaskI8": return s.fork(tag, nat(i.reg))
      case "VExtractF64": case "VReplaceF64": case "VExtractI64": case "VReplaceI64": return s.fork(tag, s.fork(nat(i.reg), nat(i.lane)))
      case "Br": case "BrIf": return s.fork(tag, nat(i.depth))
      case "Call": return s.fork(tag, nat(i.idx))
      case "Block": case "Loop": return s.fork(tag, body(i.body))
      case "If": return s.fork(tag, s.fork(body(i.then), body(i.else)))
      default:
        if ("dst" in i && "a" in i && "b" in i) return s.fork(tag, s.fork(nat(i.dst), s.fork(nat(i.a), nat(i.b))))
        if ("dst" in i && "src" in i) return s.fork(tag, s.fork(nat(i.dst), nat(i.src)))
        return s.fork(tag, leaf)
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
