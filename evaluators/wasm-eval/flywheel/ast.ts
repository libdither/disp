// Wasm-0/1 programs as TypeScript values, the trees lib/wasm/isa.disp builds for them, and a
// mirror of lib/wasm/eval.disp's graded interpreter (the proposer fingerprints with it; every
// verdict comes from wasm-eval, Cranelift and V8).
//
// Encodings (lib/prelude.disp, lib/wasm/u64.disp, lib/wasm/isa.disp; crate/src/wasm/decode.rs):
// pair = fork, nil = leaf, Nat n = n forks fork(leaf, ·), String = list of code-point Nats,
// bit 1 = leaf and 0 = stem(leaf), U64 = depth-6 balanced bit tree with the low half on the left,
// WInstr = pair(tag, payload), WFunc = pair("WFunc", pair(pair(arity, num_locals), pair(mem_words, body))),
// a WTFunc the same under "WTFunc" (its locals, memory and answer are trees; pads are the leaf).

import type { WasmEvalSession, WasmStatus } from "../../../src/eval/wasm-eval.js"
export {
  U64_MAX, BIN_OPS, SIGNED_BIN_OPS, F64_BIN_OPS, UNARY_OPS, VBIN_OPS, VUN_OPS,
  CMP_OPS, isCmp, TREE_OPS, isTreeOp, isWFunc, isWModule,
  f64ToBits, bitsToF64, dumpTreeDag, loadTreeDag,
  type BinOp, type SignedBinOp, type F64BinOp, type UnaryOp, type VBinOp, type VUnOp, type AnyBinOp,
  type TreeOp, type TreeDagNode, type TreeConstPayload, type WInstr, type WFunc, type WModule,
} from "../../../src/eval/wasm-ast.js"
import {
  U64_MAX, BIN_OPS, TREE_OPS, isTreeOp, f64ToBits, dumpTreeDag, loadTreeDag,
  type BinOp, type AnyBinOp, type UnaryOp, type VBinOp, type VUnOp, type TreeConstPayload, type WInstr, type WFunc, type WModule,
} from "../../../src/eval/wasm-ast.js"

/// Constructors named as in lib/wasm/isa.disp.
export const W = {
  const: (v: bigint | number): WInstr => ({ op: "Const", v: BigInt.asUintN(64, BigInt(v)) }),
  f64: (x: number): WInstr => ({ op: "Const", v: f64ToBits(x) }),
  lget: (i: number): WInstr => ({ op: "LGet", i }),
  lset: (i: number): WInstr => ({ op: "LSet", i }),
  ltee: (i: number): WInstr => ({ op: "LTee", i }),
  drop: { op: "Drop" } as WInstr,
  bin: (op: AnyBinOp): WInstr => ({ op }),
  un: (op: UnaryOp): WInstr => ({ op }),
  load: (off: number): WInstr => ({ op: "Load", off }),
  store: (off: number): WInstr => ({ op: "Store", off }),
  load8u: (off: number): WInstr => ({ op: "Load8U", off }),
  store8: (off: number): WInstr => ({ op: "Store8", off }),
  atomicLoad: (off = 0): WInstr => ({ op: "AtomicLoad", off }),
  atomicStore: (off = 0): WInstr => ({ op: "AtomicStore", off }),
  atomicAdd: (off = 0): WInstr => ({ op: "AtomicAdd", off }),
  atomicSub: (off = 0): WInstr => ({ op: "AtomicSub", off }),
  atomicAnd: (off = 0): WInstr => ({ op: "AtomicAnd", off }),
  atomicOr: (off = 0): WInstr => ({ op: "AtomicOr", off }),
  atomicXor: (off = 0): WInstr => ({ op: "AtomicXor", off }),
  atomicXchg: (off = 0): WInstr => ({ op: "AtomicXchg", off }),
  atomicCmpxchg: (off = 0): WInstr => ({ op: "AtomicCmpxchg", off }),
  atomicFence: { op: "AtomicFence" } as WInstr,
  vload: (reg: number, off = 0): WInstr => ({ op: "VLoad", reg, off }),
  vstore: (reg: number, off = 0): WInstr => ({ op: "VStore", reg, off }),
  vsplatF64: (reg: number): WInstr => ({ op: "VSplatF64", reg }),
  vextractF64: (reg: number, lane: 0 | 1): WInstr => ({ op: "VExtractF64", reg, lane }),
  vreplaceF64: (reg: number, lane: 0 | 1): WInstr => ({ op: "VReplaceF64", reg, lane }),
  vsplatI64: (reg: number): WInstr => ({ op: "VSplatI64", reg }),
  vextractI64: (reg: number, lane: 0 | 1): WInstr => ({ op: "VExtractI64", reg, lane }),
  vreplaceI64: (reg: number, lane: 0 | 1): WInstr => ({ op: "VReplaceI64", reg, lane }),
  vbin: (op: VBinOp, dst: number, a: number, b: number): WInstr => ({ op, dst, a, b }),
  vun: (op: VUnOp, dst: number, src: number): WInstr => ({ op, dst, src }),
  vbitmaskI64: (reg: number): WInstr => ({ op: "VBitmaskI64", reg }),
  vbitmaskI8: (reg: number): WInstr => ({ op: "VBitmaskI8", reg }),
  block: (body: WInstr[]): WInstr => ({ op: "Block", body }),
  loop: (body: WInstr[]): WInstr => ({ op: "Loop", body }),
  if: (then: WInstr[], els: WInstr[]): WInstr => ({ op: "If", then, else: els }),
  br: (depth: number): WInstr => ({ op: "Br", depth }),
  brIf: (depth: number): WInstr => ({ op: "BrIf", depth }),
  call: (idx: number): WInstr => ({ op: "Call", idx }),
  ret: { op: "Ret" } as WInstr,
  trap: { op: "Trap" } as WInstr,
  func: (arity: number, numLocals: number, memWords: number, body: WInstr[]): WFunc => ({ arity, numLocals, memWords, body }),
  tfunc: (arity: number, numLocals: number, memWords: number, body: WInstr[]): WFunc => ({ arity, numLocals, memWords, body, isTree: true }),
  module: (fns: WFunc[], entry = fns.length - 1): WModule => ({ fns, entry }),
  tmodule: (fns: WFunc[], entry = fns.length - 1): WModule => ({ fns, entry, isTree: true }),
  tleaf: { op: "TLeaf" } as WInstr,
  tconst: (c: string | TreeConstPayload): WInstr =>
    typeof c === "string" ? { op: "TConst", ternary: c } : { op: "TConst", ...c },
  tstr: (text: string): WInstr => ({ op: "TConst", ternary: tStr(text) }),
  ttag: { op: "TTag" } as WInstr,
  tchild0: { op: "TChild0" } as WInstr,
  tchild1: { op: "TChild1" } as WInstr,
  tmkstem: { op: "TMkStem" } as WInstr,
  tmkfork: { op: "TMkFork" } as WInstr,
  teq: { op: "TEq" } as WInstr,
  tapply: { op: "TApply" } as WInstr,
}

/// Every instruction, nested bodies included (the program's static size).
export function instrCount(fn: WFunc | WInstr[]): number {
  const body = Array.isArray(fn) ? fn : fn.body
  let n = 0
  for (const i of body) {
    n++
    if (i.op === "Block" || i.op === "Loop") n += instrCount(i.body)
    else if (i.op === "If") n += instrCount(i.then) + instrCount(i.else)
  }
  return n
}

/// AST nodes: one per instruction, one per payload (index, constant, offset, depth) and one per
/// nested body. Library compression counts in these.
export function nodeCount(body: WInstr[]): number {
  let n = 0
  for (const i of body) {
    n++
    if ("i" in i || "v" in i || "off" in i || "depth" in i || "idx" in i || "ternary" in i || "dag" in i) n++
    if (i.op === "Block" || i.op === "Loop") n += 1 + nodeCount(i.body)
    else if (i.op === "If") n += 2 + nodeCount(i.then) + nodeCount(i.else)
  }
  return n
}

const fmtWord = (v: bigint): string => (v === U64_MAX ? "max" : v.toString())
export function formatInstr(i: WInstr): string {
  switch (i.op) {
    case "Const": return `const ${fmtWord(i.v)}`
    case "TConst":
      if (i.dag) return `tconst(dag:${i.dag.length})`
      return `tconst(${(i.ternary ?? "0").length > 16 ? (i.ternary ?? "0").slice(0, 14) + ".." : (i.ternary ?? "0")})`
    case "LGet": case "LSet": case "LTee": return `${i.op.toLowerCase()} ${i.i}`
    case "Load": case "Store": return `${i.op.toLowerCase()} ${i.off}`
    case "Br": return `br ${i.depth}`
    case "BrIf": return `br_if ${i.depth}`
    case "Call": return `call ${i.idx}`
    case "Block": case "Loop": return `${i.op.toLowerCase()} ${formatBody(i.body)}`
    case "If": return `if ${formatBody(i.then)} else ${formatBody(i.else)}`
    default: return isTreeOp(i.op) ? i.op.toLowerCase() : i.op.replace(/([a-z])([A-Z])/g, "$1_$2").toLowerCase()
  }
}
export const formatBody = (body: WInstr[]): string => `[${body.map(formatInstr).join(", ")}]`
/// Compact disassembly: `[lget 0, lget 1, add]`.
export const formatWFunc = (fn: WFunc): string => formatBody(fn.body)

/// The disp source that builds `fn` with lib/wasm/isa.disp's constructors.
export function dispSource(fn: WFunc): string {
  const word = (v: bigint) => (v === U64_MAX ? "U64.max" : `U64.of_nat(${v})`)
  const ins = (i: WInstr): string => {
    switch (i.op) {
      case "Const": return `WInstr.Const(${word(i.v)})`
      case "TConst": return `WInstr.TConst(${i.ternary ? ternaryToDispExpr(i.ternary) : "t"})`
      case "LGet": return `WInstr.LGet(${i.i})`
      case "LSet": return `WInstr.LSet(${i.i})`
      case "LTee": return `WInstr.LTee(${i.i})`
      case "Load": return `WInstr.Load(${i.off})`
      case "Store": return `WInstr.Store(${i.off})`
      case "Br": return `WInstr.Br(${i.depth})`
      case "BrIf": return `WInstr.BrIf(${i.depth})`
      case "Call": return `WInstr.Call(${i.idx})`
      case "Block": return `WInstr.Block(${body(i.body)})`
      case "Loop": return `WInstr.Loop(${body(i.body)})`
      case "If": return `WInstr.If(${body(i.then)}, ${body(i.else)})`
      default: return `WInstr.${i.op}`
    }
  }
  const body = (b: WInstr[]) => `[${b.map(ins).join(", ")}]`
  return `${fn.isTree ? "WTFunc.new" : "WFunc.new"}(${fn.arity}, ${fn.numLocals}, ${fn.memWords}, ${body(fn.body)})`
}

/// The disp source that builds `m` with lib/wasm/isa.disp's `WModule.new`/`WTModule.new`.
export function dispModuleSource(m: WModule): string {
  return `${m.isTree ? "WTModule.new" : "WModule.new"}([${m.fns.map(dispSource).join(", ")}], ${m.entry})`
}

// ---- Trees, as ternary text (0 leaf, 1 stem, 2 fork) and as session handles

const tPair = (a: string, b: string) => "2" + a + b
const tList = (xs: string[]) => xs.reduceRight((acc, x) => tPair(x, acc), "0")
const tNat = (n: number) => "20".repeat(n) + "0"
const tStr = (s: string) => tList([...s].map(c => tNat(c.codePointAt(0)!)))
function ternaryToDispExpr(tern: string): string {
  let pos = 0
  const go = (): string => {
    const ch = tern[pos++]
    if (ch === "0") return "t"
    if (ch === "1") return `t(${go()})`
    if (ch === "2") return `pair(${go()}, ${go()})`
    return "t"
  }
  return go()
}
function tWord(v: bigint, width: number): string {
  if (width === 1) return v & 1n ? "0" : "10"
  const h = width / 2
  return tPair(tWord(v & ((1n << BigInt(h)) - 1n), h), tWord(v >> BigInt(h), h))
}
export const ternaryU64 = (v: bigint) => tWord(BigInt.asUintN(64, v), 64)
function tInstr(i: WInstr): string {
  const tag = (p: string) => tPair(tStr(i.op), p)
  switch (i.op) {
    case "Const": return tag(ternaryU64(i.v))
    case "TConst": return tag(i.ternary ?? "0")
    case "LGet": case "LSet": case "LTee": return tag(tNat(i.i))
    case "Load": case "Store": return tag(tNat(i.off))
    case "Br": case "BrIf": return tag(tNat(i.depth))
    case "Call": return tag(tNat(i.idx))
    case "Block": case "Loop": return tag(tList(i.body.map(tInstr)))
    case "If": return tag(tPair(tList(i.then.map(tInstr)), tList(i.else.map(tInstr))))
    default: return tag("0")
  }
}
/// The ternary of `fn`'s tree (what `dumpTernary` prints for the isa.disp-built program).
export const wfuncTernary = (fn: WFunc): string =>
  tPair(tStr(fn.isTree ? "WTFunc" : "WFunc"), tPair(tPair(tNat(fn.arity), tNat(fn.numLocals)), tPair(tNat(fn.memWords), tList(fn.body.map(tInstr)))))

/// Builds trees in one session, sharing every tag, Nat and word it has built. All cached handles
/// are reported by `roots()`, so a caller can keep them across `endScope`.
export class TreeBuilder {
  readonly s: WasmEvalSession
  #leaf: number
  #nats: number[] = []
  #strs = new Map<string, number>()
  #words = new Map<bigint, number>()
  #zeros: number[] = []
  #roots: number[] = []

  constructor(s: WasmEvalSession) {
    this.s = s
    this.#leaf = s.leaf()
    this.#nats.push(this.#leaf)
    let z = s.stem(this.#leaf)
    this.#zeros.push(z)
    for (let k = 1; k <= 6; k++) this.#zeros.push((z = s.fork(z, z)))
    this.#roots.push(this.#leaf, ...this.#zeros)
    for (const op of ["WFunc", "WTFunc", "WModule", "WTModule", ...TREE_OPS, "Const", "TConst", "LGet", "LSet", "LTee", "Drop", "Ret", "Trap", "Call", "Load", "Store", "Block", "Loop", "If", "Br", "BrIf", ...BIN_OPS]) this.str(op)
    for (const v of [0n, 1n, 2n, 3n, U64_MAX]) this.u64(v)
    this.nat(16)
  }

  /// Handles to keep alive across `endScope`.
  roots(): number[] { return this.#roots }
  get leaf(): number { return this.#leaf }
  pair(a: number, b: number): number { return this.s.fork(a, b) }

  nat(n: number): number {
    while (this.#nats.length <= n) {
      const h = this.s.fork(this.#leaf, this.#nats[this.#nats.length - 1])
      this.#nats.push(h)
      this.#roots.push(h)
    }
    return this.#nats[n]
  }

  list(xs: number[]): number {
    let h = this.#leaf
    for (let i = xs.length - 1; i >= 0; i--) h = this.s.fork(xs[i], h)
    return h
  }

  str(text: string): number {
    let h = this.#strs.get(text)
    if (h === undefined) {
      h = this.list([...text].map(c => this.nat(c.codePointAt(0)!)))
      this.#strs.set(text, h)
      this.#roots.push(h)
    }
    return h
  }

  /// A U64 word (lib/wasm/u64.disp): all-zero subtrees are the shared `zeros[k]`.
  u64(v: bigint): number {
    v = BigInt.asUintN(64, v)
    const cached = this.#words.get(v)
    if (cached !== undefined) return cached
    const go = (x: bigint, k: number): number => {
      if (x === 0n) return this.#zeros[k]
      if (k === 0) return this.#leaf
      const h = 1n << BigInt(1 << (k - 1))
      return this.s.fork(go(x & (h - 1n), k - 1), go(x >> BigInt(1 << (k - 1)), k - 1))
    }
    const h = go(v, 6)
    if (this.#words.size < 4096) {
      this.#words.set(v, h)
      this.#roots.push(h)
    }
    return h
  }

  u64List(vs: bigint[]): number { return this.list(vs.map(v => this.u64(v))) }

  fromTernary(tern: string): number {
    const stack: number[] = []
    for (let i = tern.length - 1; i >= 0; i--) {
      const ch = tern[i]
      if (ch === "0") stack.push(this.#leaf)
      else if (ch === "1") {
        if (stack.length < 1) throw new Error(`TreeBuilder.fromTernary: stack underflow at ${i}`)
        stack.push(this.s.stem(stack.pop()!))
      } else if (ch === "2") {
        if (stack.length < 2) throw new Error(`TreeBuilder.fromTernary: stack underflow at ${i}`)
        const l = stack.pop()!
        const r = stack.pop()!
        stack.push(this.s.fork(l, r))
      } else {
        throw new Error(`TreeBuilder.fromTernary: unexpected '${ch}' at ${i}`)
      }
    }
    if (stack.length !== 1) throw new Error(`TreeBuilder.fromTernary: malformed ternary (stack=${stack.length})`)
    return stack[0]
  }

  instr(i: WInstr): number {
    const tag = this.str(i.op)
    switch (i.op) {
      case "Const": return this.pair(tag, this.u64(i.v))
      case "TConst": return this.pair(tag, loadTreeDag(this.s, i, this.#leaf))
      case "LGet": case "LSet": case "LTee": return this.pair(tag, this.nat(i.i))
      case "Load": case "Store": case "Load8U": case "Store8":
      case "AtomicLoad": case "AtomicStore": case "AtomicCmpxchg":
      case "AtomicAdd": case "AtomicSub": case "AtomicAnd": case "AtomicOr": case "AtomicXor": case "AtomicXchg":
        return this.pair(tag, this.nat(i.off))
      case "VLoad": case "VStore": return this.pair(tag, this.pair(this.nat(i.reg), this.nat(i.off)))
      case "VSplatF64": case "VSplatI64": case "VBitmaskI64": case "VBitmaskI8": return this.pair(tag, this.nat(i.reg))
      case "VExtractF64": case "VReplaceF64": case "VExtractI64": case "VReplaceI64": return this.pair(tag, this.pair(this.nat(i.reg), this.nat(i.lane)))
      case "Br": case "BrIf": return this.pair(tag, this.nat(i.depth))
      case "Call": return this.pair(tag, this.nat(i.idx))
      case "Block": case "Loop": return this.pair(tag, this.body(i.body))
      case "If": return this.pair(tag, this.pair(this.body(i.then), this.body(i.else)))
      default:
        if ("dst" in i && "a" in i && "b" in i) return this.pair(tag, this.pair(this.nat(i.dst), this.pair(this.nat(i.a), this.nat(i.b))))
        if ("dst" in i && "src" in i) return this.pair(tag, this.pair(this.nat(i.dst), this.nat(i.src)))
        return this.pair(tag, this.#leaf)
    }
  }

  body(b: WInstr[]): number { return this.list(b.map(i => this.instr(i))) }

  func(fn: WFunc): number {
    const sizes = this.pair(this.nat(fn.arity), this.nat(fn.numLocals))
    return this.pair(this.str(fn.isTree ? "WTFunc" : "WFunc"), this.pair(sizes, this.pair(this.nat(fn.memWords), this.body(fn.body))))
  }

  module(m: WModule): number {
    return this.pair(this.str(m.isTree ? "WTModule" : "WModule"), this.pair(this.list(m.fns.map(f => this.func(f))), this.nat(m.entry)))
  }

  /// wasm_exec's input: pair(pair(args, mem_init), fuel).
  input(args: bigint[], mem: bigint[], fuel: number): number {
    return this.pair(this.pair(this.u64List(args), this.u64List(mem)), this.nat(fuel))
  }

  /// Nat n: n forks fork(leaf, ·) (the same handles as `nat`)
  natTree(n: number): number { return this.nat(n) }
  listTree(xs: number[]): number { return this.list(xs) }
  /// A Nat tree's value, or null when the tree is not a Nat.
  readNat(h: number): number | null {
    let n = 0
    for (;;) {
      const c = this.s.classify!(h)
      if (c.tag === "leaf") return n
      if (c.tag !== "fork" || this.s.classify!(c.left).tag !== "leaf") return null
      n++
      h = c.right
    }
  }
  /// A list tree's items, or null when the tree is not a list.
  readList(h: number): number[] | null {
    const out: number[] = []
    for (;;) {
      const c = this.s.classify!(h)
      if (c.tag === "leaf") return out
      if (c.tag !== "fork") return null
      out.push(c.left)
      h = c.right
    }
  }
  /// wasm_exec's input for a WTFunc: the args and memory as trees.
  treeInput(args: number[], mem: number[], fuel: number): number {
    return this.pair(this.pair(this.list(args), this.list(mem)), this.nat(fuel))
  }
  /// A JsTree in this session's arena.
  fromJs(x: JsTree): number {
    let h = this.#js.get(x.id)
    if (h === undefined) {
      h = x.tag === 0 ? this.#leaf : x.tag === 1 ? this.s.stem(this.fromJs(x.a!)) : this.s.fork(this.fromJs(x.a!), this.fromJs(x.b!))
      this.#js.set(x.id, h)
      this.#roots.push(h)
    }
    return h
  }
  #js = new Map<number, number>()
}

const builders = new WeakMap<WasmEvalSession, TreeBuilder>()
/// The session's shared builder.
export function treeBuilder(session: WasmEvalSession): TreeBuilder {
  let b = builders.get(session)
  if (!b) builders.set(session, (b = new TreeBuilder(session)))
  return b
}

/// The canonical tree of `fn` in `session`'s arena, the one `w_func(...)` builds in disp.
export const buildWFunc = (session: WasmEvalSession, fn: WFunc): number => treeBuilder(session).func(fn)

/// The canonical tree of `m` in `session`'s arena, the one `w_module(...)`/`wt_module(...)` builds in disp.
export const buildWModule = (session: WasmEvalSession, m: WModule): number => treeBuilder(session).module(m)

/// Read a U64 tree back (low half on the left, bit 1 = leaf).
export function readU64(s: WasmEvalSession, h: number): bigint {
  const go = (x: number, k: number): bigint => {
    const c = s.classify!(x)
    if (k === 0) {
      if (c.tag === "leaf") return 1n
      if (c.tag === "stem") return 0n
      throw new Error("readU64: not a bit")
    }
    if (c.tag !== "fork") throw new Error("readU64: not a word")
    return go(c.left, k - 1) | (go(c.right, k - 1) << BigInt(1 << (k - 1)))
  }
  return go(h, 6)
}

/// Read an ASCII string tree back, or null when malformed.
export function readStr(s: WasmEvalSession, h: number): string | null {
  const b = treeBuilder(s)
  const items = b.readList(h)
  if (!items) return null
  const chars: number[] = []
  for (const ch of items) {
    const code = b.readNat(ch)
    if (code === null || code > 127) return null
    chars.push(code)
  }
  return String.fromCharCode(...chars)
}

/// Read a `WFunc` or `WTFunc` tree handle back into a TS `WFunc` (inverse of `buildWFunc`).
export function readWFunc(s: WasmEvalSession, h: number): WFunc | null {
  const b = treeBuilder(s)
  const fork = (x: number): [number, number] | null => {
    const c = s.classify!(x)
    return c.tag === "fork" ? [c.left, c.right] : null
  }
  const top = fork(h)
  if (!top) return null
  const kind = readStr(s, top[0])
  if (kind !== "WFunc" && kind !== "WTFunc") return null
  const inner = fork(top[1])
  if (!inner) return null
  const sizes = fork(inner[0])
  const rest = fork(inner[1])
  if (!sizes || !rest) return null
  const arity = b.readNat(sizes[0])
  const numLocals = b.readNat(sizes[1])
  const memWords = b.readNat(rest[0])
  if (arity === null || numLocals === null || memWords === null) return null

  const readBody = (bh: number): WInstr[] | null => {
    const items = b.readList(bh)
    if (!items) return null
    const out: WInstr[] = []
    for (const ih of items) {
      const p = fork(ih)
      if (!p) return null
      const tag = readStr(s, p[0])
      if (!tag) return null
      switch (tag) {
        case "Const": out.push({ op: "Const", v: readU64(s, p[1]) }); break
        case "TConst": out.push({ op: "TConst", ...dumpTreeDag(s, p[1]) }); break
        case "LGet": case "LSet": case "LTee": {
          const i = b.readNat(p[1])
          if (i === null) return null
          out.push({ op: tag, i }); break
        }
        case "Load": case "Store": {
          const off = b.readNat(p[1])
          if (off === null) return null
          out.push({ op: tag, off }); break
        }
        case "Br": case "BrIf": {
          const depth = b.readNat(p[1])
          if (depth === null) return null
          out.push({ op: tag, depth }); break
        }
        case "Call": {
          const idx = b.readNat(p[1])
          if (idx === null) return null
          out.push({ op: "Call", idx }); break
        }
        case "Block": case "Loop": {
          const sub = readBody(p[1])
          if (!sub) return null
          out.push({ op: tag, body: sub }); break
        }
        case "If": {
          const br = fork(p[1])
          if (!br) return null
          const t = readBody(br[0]), e = readBody(br[1])
          if (!t || !e) return null
          out.push({ op: "If", then: t, else: e }); break
        }
        case "Drop": case "Ret": case "Trap":
        case "TLeaf": case "TTag": case "TChild0": case "TChild1": case "TMkStem": case "TMkFork": case "TEq": case "TApply":
          out.push({ op: tag }); break
        default:
          if ((BIN_OPS as readonly string[]).includes(tag)) out.push({ op: tag as BinOp })
          else return null
      }
    }
    return out
  }
  const body = readBody(rest[1])
  if (!body) return null
  return { arity, numLocals, memWords, body, ...(kind === "WTFunc" ? { isTree: true } : {}) }
}

// ---- lib/wasm/eval.disp, mirrored

export interface WRun {
  status: WasmStatus
  value: bigint
  mem: bigint[]
  ops: number
  misses: number
}

const M = U64_MAX
export function binop(op: BinOp, a: bigint, b: bigint): bigint | null {
  switch (op) {
    case "Add": return (a + b) & M
    case "Sub": return (a - b) & M
    case "Mul": return (a * b) & M
    case "DivU": return b === 0n ? null : a / b
    case "RemU": return b === 0n ? null : a % b
    case "And": return a & b
    case "Or": return a | b
    case "Xor": return a ^ b
    case "Shl": return (a << (b & 63n)) & M
    case "ShrU": return a >> (b & 63n)
    case "Eq": return a === b ? 1n : 0n
    case "LtU": return a < b ? 1n : 0n
    case "LeU": return a <= b ? 1n : 0n
  }
}

class Stop { constructor(readonly status: WasmStatus) {} }
type Flow = { k: "next" } | { k: "br"; d: number } | { k: "ret" }

/// lib/wasm/eval.disp's `wasm_exec`, rule for rule (status, value, memory, ops, misses).
export function evalWFunc(fn: WFunc, args: bigint[], memInit: bigint[], fuel: number): WRun {
  const locals = [...Array.from({ length: fn.arity }, (_, i) => args[i] ?? 0n), ...Array(fn.numLocals).fill(0n)]
  const mem = Array.from({ length: fn.memWords }, (_, i) => memInit[i] ?? 0n)
  const cache: (bigint | null)[] = Array(16).fill(null)
  const stack: bigint[] = []
  let ops = 0, misses = 0
  const pop = () => {
    if (stack.length === 0) throw new Stop("Underflow")
    return stack.pop()!
  }
  const index = (addr: bigint, off: number) => {
    const idx = addr + BigInt(off)
    if (idx > M || idx >= BigInt(fn.memWords)) throw new Stop("OOB")
    const line = idx >> 3n, slot = Number(line & 15n)
    if (cache[slot] !== line) {
      cache[slot] = line
      misses++
    }
    return Number(idx)
  }
  const label = (f: Flow): Flow => (f.k === "br" ? (f.d === 0 ? { k: "next" } : { k: "br", d: f.d - 1 }) : f)
  const run = (body: WInstr[]): Flow => {
    for (const i of body) {
      if (ops >= fuel) throw new Stop("Fuel")
      ops++
      switch (i.op) {
        case "Const": stack.push(i.v); break
        case "LGet":
          if (i.i >= locals.length) throw new Stop("BadLocal")
          stack.push(locals[i.i]); break
        case "LSet": case "LTee": {
          const v = pop()
          if (i.i >= locals.length) throw new Stop("BadLocal")
          locals[i.i] = v
          if (i.op === "LTee") stack.push(v)
          break
        }
        case "Drop": pop(); break
        case "Load": stack.push(mem[index(pop(), i.off)]); break
        case "Store": {
          const v = pop(), addr = pop()
          mem[index(addr, i.off)] = v
          break
        }
        case "Br": return { k: "br", d: i.depth }
        case "BrIf": if (pop() !== 0n) return { k: "br", d: i.depth }; break
        case "Ret": return { k: "ret" }
        case "Trap": throw new Stop("Trap")
        case "Block": { const f = label(run(i.body)); if (f.k !== "next") return f; break }
        case "If": { const c = pop(); const f = label(run(c !== 0n ? i.then : i.else)); if (f.k !== "next") return f; break }
        case "Loop": {
          let f: Flow
          for (;;) {
            f = run(i.body)
            if (!(f.k === "br" && f.d === 0)) break
          }
          f = label(f)
          if (f.k !== "next") return f
          break
        }
        default: {
          const b = pop(), a = pop()
          const r = binop(i.op as BinOp, a, b)
          if (r === null) throw new Stop("DivZero")
          stack.push(r)
        }
      }
    }
    return { k: "next" }
  }
  if (fn.isTree) throw new Error("evalWFunc: a WTFunc (use evalWTFunc)")
  try {
    run(fn.body)
  } catch (e) {
    if (e instanceof Stop) return { status: e.status, value: 0n, mem, ops, misses }
    throw e
  }
  if (stack.length === 0) return { status: "Underflow", value: 0n, mem, ops, misses }
  return { status: "Done", value: stack[stack.length - 1], mem, ops, misses }
}

// ---- Trees in JS, hash-consed (equal trees are the same object), and lib/wasm/eval.disp over them

export interface JsTree {
  readonly id: number
  readonly tag: 0 | 1 | 2
  readonly a?: JsTree
  readonly b?: JsTree
}
const jsNodes = new Map<string, JsTree>()
const LEAF: JsTree = { id: 0, tag: 0 }
function jsNode(tag: 1 | 2, a: JsTree, b?: JsTree): JsTree {
  const key = tag === 1 ? `${a.id}` : `${a.id},${b!.id}`
  let n = jsNodes.get(key)
  if (!n) jsNodes.set(key, (n = { id: jsNodes.size + 1, tag, a, b }))
  return n
}
const jsNats: JsTree[] = [LEAF]
const jsWords = new Map<bigint, JsTree>()
/// Tree constructors and encodings, as lib/prelude.disp and lib/wasm/u64.disp have them.
export const J = {
  leaf: LEAF,
  stem: (a: JsTree): JsTree => jsNode(1, a),
  fork: (a: JsTree, b: JsTree): JsTree => jsNode(2, a, b),
  nat(n: number): JsTree {
    while (jsNats.length <= n) jsNats.push(J.fork(LEAF, jsNats[jsNats.length - 1]))
    return jsNats[n]
  },
  list: (xs: JsTree[]): JsTree => xs.reduceRight((acc, x) => J.fork(x, acc), LEAF),
  str: (s: string): JsTree => J.list([...s].map(c => J.nat(c.codePointAt(0)!))),
  u64(v: bigint): JsTree {
    v = BigInt.asUintN(64, v)
    let h = jsWords.get(v)
    if (h) return h
    const go = (x: bigint, k: number): JsTree => {
      if (k === 0) return x & 1n ? LEAF : J.stem(LEAF)
      const w = BigInt(1 << (k - 1))
      return J.fork(go(x & ((1n << w) - 1n), k - 1), go(x >> w, k - 1))
    }
    h = go(v, 6)
    if (jsWords.size < 4096) jsWords.set(v, h)
    return h
  },
  /// The U64 word a tree encodes, or null.
  word(x: JsTree): bigint | null {
    const go = (t: JsTree, k: number): bigint | null => {
      if (k === 0) return t.tag === 0 ? 1n : t.tag === 1 && t.a!.tag === 0 ? 0n : null
      if (t.tag !== 2) return null
      const lo = go(t.a!, k - 1), hi = go(t.b!, k - 1)
      return lo === null || hi === null ? null : lo | (hi << BigInt(1 << (k - 1)))
    }
    return go(x, 6)
  },
  readNat(x: JsTree): number | null {
    let n = 0
    for (; x.tag === 2 && x.a!.tag === 0; x = x.b!) n++
    return x.tag === 0 ? n : null
  },
  ternary(x: JsTree): string {
    const out: string[] = []
    const go = (t: JsTree) => { out.push(String(t.tag)); if (t.a) go(t.a); if (t.b) go(t.b) }
    go(x)
    return out.join("")
  },
}

export interface WTRun {
  /// "Opaque": a word op met a tree that is no U64 word (eval.disp answers something; the mirror
  /// does not say what)
  status: WasmStatus | "Opaque"
  value: JsTree
  mem: JsTree[]
  ops: number
  misses: number
}

type TVal = JsTree | bigint
class Opaque {}
const asTree = (v: TVal): JsTree => (typeof v === "bigint" ? J.u64(v) : v)
function asWord(v: TVal): bigint {
  if (typeof v === "bigint") return v
  const w = J.word(v)
  if (w === null) throw new Opaque()
  return w
}

/// lib/wasm/eval.disp's `wasm_exec` on a WTFunc, rule for rule: locals, memory and the answer
/// are trees (the leaf pads them); words are U64 trees.
export function evalWTFunc(fn: WFunc, args: JsTree[], memInit: JsTree[], fuel: number): WTRun {
  const locals: TVal[] = [...Array.from({ length: fn.arity }, (_, i) => args[i] ?? LEAF), ...Array(fn.numLocals).fill(LEAF)]
  const mem: TVal[] = Array.from({ length: fn.memWords }, (_, i) => memInit[i] ?? LEAF)
  const cache: (bigint | null)[] = Array(16).fill(null)
  const stack: TVal[] = []
  let ops = 0, misses = 0
  const pop = () => {
    if (stack.length === 0) throw new Stop("Underflow")
    return stack.pop()!
  }
  const index = (addr: bigint, off: number) => {
    const idx = addr + BigInt(off)
    if (idx > M || idx >= BigInt(fn.memWords)) throw new Stop("OOB")
    const line = idx >> 3n, slot = Number(line & 15n)
    if (cache[slot] !== line) {
      cache[slot] = line
      misses++
    }
    return Number(idx)
  }
  const label = (f: Flow): Flow => (f.k === "br" ? (f.d === 0 ? { k: "next" } : { k: "br", d: f.d - 1 }) : f)
  const run = (body: WInstr[]): Flow => {
    for (const i of body) {
      if (ops >= fuel) throw new Stop("Fuel")
      ops++
      switch (i.op) {
        case "Const": stack.push(i.v); break
        case "LGet":
          if (i.i >= locals.length) throw new Stop("BadLocal")
          stack.push(locals[i.i]); break
        case "LSet": case "LTee": {
          const v = pop()
          if (i.i >= locals.length) throw new Stop("BadLocal")
          locals[i.i] = v
          if (i.op === "LTee") stack.push(v)
          break
        }
        case "Drop": pop(); break
        case "Load": stack.push(mem[index(asWord(pop()), i.off)]); break
        case "Store": {
          const v = pop(), addr = asWord(pop())
          mem[index(addr, i.off)] = v
          break
        }
        case "Br": return { k: "br", d: i.depth }
        case "BrIf": if (asWord(pop()) !== 0n) return { k: "br", d: i.depth }; break
        case "Ret": return { k: "ret" }
        case "Trap": throw new Stop("Trap")
        case "Block": { const f = label(run(i.body)); if (f.k !== "next") return f; break }
        case "If": { const c = asWord(pop()); const f = label(run(c !== 0n ? i.then : i.else)); if (f.k !== "next") return f; break }
        case "Loop": {
          let f: Flow
          for (;;) {
            f = run(i.body)
            if (!(f.k === "br" && f.d === 0)) break
          }
          f = label(f)
          if (f.k !== "next") return f
          break
        }
        case "TLeaf": stack.push(LEAF); break
        case "TConst": {
          if (i.dag && i.dag.length > 0) {
            const nodes: JsTree[] = new Array(i.dag.length)
            for (let k = 0; k < i.dag.length; k++) {
              const n = i.dag[k]
              if (n === 0) nodes[k] = LEAF
              else if (n[0] === 1) nodes[k] = J.stem(nodes[n[1]])
              else nodes[k] = J.fork(nodes[n[1]], nodes[n[2]])
            }
            stack.push(nodes[nodes.length - 1])
          } else {
            const tern = i.ternary ?? "0"
            let pos = 0
            const parse = (): JsTree => {
              const ch = tern[pos++]
              if (ch === "0") return LEAF
              if (ch === "1") return J.stem(parse())
              return J.fork(parse(), parse())
            }
            stack.push(parse())
          }
          break
        }
        case "TTag": stack.push(BigInt(asTree(pop()).tag)); break
        case "TChild0": { const v = asTree(pop()); stack.push(v.a ?? LEAF); break }
        case "TChild1": { const v = asTree(pop()); stack.push(v.tag === 2 ? v.b! : LEAF); break }
        case "TMkStem": stack.push(J.stem(asTree(pop()))); break
        case "TMkFork": { const r = asTree(pop()), l = asTree(pop()); stack.push(J.fork(l, r)); break }
        case "TEq": { const b = asTree(pop()), a = asTree(pop()); stack.push(a === b ? 1n : 0n); break }
        case "TApply": throw new Opaque()
        default: {
          const b = asWord(pop()), a = asWord(pop())
          const r = binop(i.op as BinOp, a, b)
          if (r === null) throw new Stop("DivZero")
          stack.push(r)
        }
      }
    }
    return { k: "next" }
  }
  const memOut = () => mem.map(asTree)
  try {
    run(fn.body)
  } catch (e) {
    if (e instanceof Stop) return { status: e.status, value: LEAF, mem: memOut(), ops, misses }
    if (e instanceof Opaque) return { status: "Opaque", value: LEAF, mem: memOut(), ops, misses }
    throw e
  }
  if (stack.length === 0) return { status: "Underflow", value: LEAF, mem: memOut(), ops, misses }
  return { status: "Done", value: asTree(stack[stack.length - 1]), mem: memOut(), ops, misses }
}
