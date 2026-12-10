// Pure TypeScript WebAssembly 1.0 binary emitter & runtime binder for Disp's `WTModule` ISA
// (`src/eval/wasm-ast.ts`, `lib/wasm/isa.disp`, `lib/wasm/fo_compiler.disp`).
//
// Zero Node-only dependencies — runs identically in Node (V8) and browsers (Web Workers),
// allowing Disp functions compiled via the Flywheel (`CoreExpr -> FO_IR -> WTModule`) to
// execute natively in WebAssembly over ANY Disp `Session<number>` tree arena (such as
// `RustEagerBrowserSession` or `rust-eager-native`).

import type { Classification, EvalStats, Session } from "./types.js"
import { loadTreeDag, type TreeConstPayload, type WFunc, type WInstr, type WModule } from "./wasm-ast.js"

/// Serialized tree constant entry: either a compact ternary string or a DAG-preserving `TreeConstPayload`.
export type TreeConstEntry = string | TreeConstPayload

const I32 = 0x7f
const I64 = 0x7e
const VOID = 0x40

const OP = {
  UNREACHABLE: 0x00,
  BLOCK: 0x02,
  LOOP: 0x03,
  IF: 0x04,
  ELSE: 0x05,
  END: 0x0b,
  BR: 0x0c,
  BR_IF: 0x0d,
  RETURN: 0x0f,
  CALL: 0x10,
  DROP: 0x1a,
  LOCAL_GET: 0x20,
  LOCAL_SET: 0x21,
  LOCAL_TEE: 0x22,
  I32_CONST: 0x41,
  I64_CONST: 0x42,
  I32_EQZ: 0x45,
  I64_EQZ: 0x50,
  I64_EQ: 0x51,
  I64_LT_U: 0x54,
  I64_LE_U: 0x58,
  I64_ADD: 0x7c,
  I64_SUB: 0x7d,
  I64_MUL: 0x7e,
  I64_DIV_U: 0x80,
  I64_REM_U: 0x82,
  I64_AND: 0x83,
  I64_OR: 0x84,
  I64_XOR: 0x85,
  I64_SHL: 0x86,
  I64_SHR_U: 0x88,
  I64_EXTEND_I32_U: 0xad,
} as const

// Fixed tree-host import table (indices 0..8)
const IMP_T_LEAF = 0
const IMP_T_TAG = 1
const IMP_T_CHILD0 = 2
const IMP_T_CHILD1 = 3
const IMP_T_MK_STEM = 4
const IMP_T_MK_FORK = 5
const IMP_T_EQ = 6
const IMP_T_APPLY = 7
const IMP_T_CONST = 8
const IMPORT_COUNT = 9

function uleb(out: number[], v: number): void {
  let x = v >>> 0
  for (;;) {
    let b = x & 0x7f
    x >>>= 7
    if (x !== 0) b |= 0x80
    out.push(b)
    if (x === 0) break
  }
}

function slebBig(out: number[], v: bigint): void {
  let x = v
  for (;;) {
    const b = Number(x & 0x7fn)
    x >>= 7n
    const done = (x === 0n && (b & 0x40) === 0) || (x === -1n && (b & 0x40) !== 0)
    out.push(done ? b : b | 0x80)
    if (done) break
  }
}

function sleb32(out: number[], v: number): void {
  slebBig(out, BigInt(v | 0))
}

function strBytes(out: number[], s: string): void {
  const bs = new TextEncoder().encode(s)
  uleb(out, bs.length)
  for (let i = 0; i < bs.length; i++) out.push(bs[i])
}

function section(out: number[], id: number, body: number[]): void {
  out.push(id)
  uleb(out, body.length)
  for (let i = 0; i < body.length; i++) out.push(body[i])
}

export interface EmittedWasm {
  bytes: Uint8Array<ArrayBuffer>
  tconsts: TreeConstEntry[]
  exports: Record<string, { arity: number }>
}

export interface NamedWModule {
  name: string
  module: WModule
}

/// Emit one or more `WTModule`s into a single valid WebAssembly 1.0 binary (`Uint8Array`)
/// with one exported WASM function per named entry, sharing deduplicated `TConst` ternary strings.
export function emitMultiExportWasm(entries: readonly NamedWModule[]): EmittedWasm {
  // Flatten all functions across entries, offsetting internal `Call(idx)` targets cleanly.
  const allFns: { fn: WFunc; callBase: number }[] = []
  const exportMap: { name: string; funcIdx: number; arity: number }[] = []

  for (const entry of entries) {
    const base = allFns.length
    for (const f of entry.module.fns) {
      allFns.push({ fn: f, callBase: base })
    }
    const entryFn = entry.module.fns[entry.module.entry]
    exportMap.push({
      name: entry.name,
      funcIdx: IMPORT_COUNT + base + entry.module.entry,
      arity: entryFn.arity,
    })
  }

  // Deduplicated `TConst` constant pool (supports both ternary strings and DAG-safe payloads)
  const tconsts: TreeConstEntry[] = []
  const tconstIdx = new Map<string, number>()
  const internTConst = (c: TreeConstPayload): number => {
    const entry: TreeConstEntry = c.dag && c.dag.length > 0 ? { dag: c.dag } : (c.ternary ?? "0")
    const key = typeof entry === "string" ? `t:${entry}` : `d:${JSON.stringify(entry.dag)}`
    let idx = tconstIdx.get(key)
    if (idx === undefined) {
      idx = tconsts.length
      tconsts.push(entry)
      tconstIdx.set(key, idx)
    }
    return idx
  }

  // Function signature deduplication for Type section
  const typeSigs: { params: number[]; results: number[] }[] = []
  const typeKeyMap = new Map<string, number>()
  const internType = (params: number[], results: number[]): number => {
    const key = `${params.join(",")}->${results.join(",")}`
    let idx = typeKeyMap.get(key)
    if (idx === undefined) {
      idx = typeSigs.length
      typeSigs.push({ params, results })
      typeKeyMap.set(key, idx)
    }
    return idx
  }

  // Import types
  const impSpecs: { name: string; params: number[]; results: number[] }[] = [
    { name: "t_leaf", params: [], results: [I64] },
    { name: "t_tag", params: [I64], results: [I64] },
    { name: "t_child0", params: [I64], results: [I64] },
    { name: "t_child1", params: [I64], results: [I64] },
    { name: "t_mk_stem", params: [I64], results: [I64] },
    { name: "t_mk_fork", params: [I64, I64], results: [I64] },
    { name: "t_eq", params: [I64, I64], results: [I64] },
    { name: "t_apply", params: [I64, I64], results: [I64] },
    { name: "t_const", params: [I32], results: [I64] },
  ]
  const impTypeIds = impSpecs.map(s => internType(s.params, s.results))
  const fnTypeIds = allFns.map(({ fn }) =>
    internType(new Array(fn.arity).fill(I64), [I64]),
  )

  // Compute static stack delta for an instruction sequence (to pick `VOID` vs `I64` blocktype).
  const instrDelta = (ins: WInstr, callBase: number): number => {
    switch (ins.op) {
      case "Const":
      case "TConst":
      case "TLeaf":
      case "LGet":
        return 1
      case "LSet":
      case "Drop":
      case "BrIf":
        return -1
      case "LTee":
      case "TTag":
      case "TChild0":
      case "TChild1":
      case "TMkStem":
      case "Load":
        return 0
      case "TMkFork":
      case "TEq":
      case "TApply":
      case "Add":
      case "Sub":
      case "Mul":
      case "DivU":
      case "RemU":
      case "And":
      case "Or":
      case "Xor":
      case "Shl":
      case "ShrU":
      case "Eq":
      case "LtU":
      case "LeU":
        return -1
      case "Store":
        return -2
      case "Call": {
        const target = allFns[callBase + ins.idx]
        return 1 - (target?.fn.arity ?? 0)
      }
      case "If": {
        const th = seqDelta(ins.then, callBase)
        return -1 + th
      }
      case "Block":
      case "Loop":
        return seqDelta(ins.body, callBase)
      case "Ret":
      case "Trap":
      case "Br":
        return 0
      case "VExtractF64":
      case "VExtractI64":
      case "VBitmaskI64":
      case "VBitmaskI8":
        return 1
      case "VLoad":
      case "VStore":
      case "VSplatF64":
      case "VReplaceF64":
      case "VSplatI64":
      case "VReplaceI64":
      case "DivS":
      case "RemS":
      case "ShrS":
      case "LtS":
      case "LeS":
      case "FAdd":
      case "FSub":
      case "FMul":
      case "FDiv":
      case "FMin":
      case "FMax":
      case "FEq":
      case "FLt":
      case "FLe":
      case "AtomicAdd":
      case "AtomicSub":
      case "AtomicAnd":
      case "AtomicOr":
      case "AtomicXor":
      case "AtomicXchg":
        return -1
      case "Store8":
      case "AtomicStore":
      case "AtomicCmpxchg":
        return -2
      default:
        return 0
    }
  }
  const seqDelta = (seq: readonly WInstr[], callBase: number): number => {
    let d = 0
    for (const ins of seq) d += instrDelta(ins, callBase)
    return d
  }

  const emitSeq = (out: number[], seq: readonly WInstr[], callBase: number): void => {
    for (const ins of seq) {
      switch (ins.op) {
        case "Const":
          out.push(OP.I64_CONST)
          slebBig(out, BigInt.asIntN(64, ins.v))
          break
        case "TLeaf":
          out.push(OP.CALL)
          uleb(out, IMP_T_LEAF)
          break
        case "TConst":
          out.push(OP.I32_CONST)
          sleb32(out, internTConst(ins))
          out.push(OP.CALL)
          uleb(out, IMP_T_CONST)
          break
        case "LGet":
          out.push(OP.LOCAL_GET)
          uleb(out, ins.i)
          break
        case "LSet":
          out.push(OP.LOCAL_SET)
          uleb(out, ins.i)
          break
        case "LTee":
          out.push(OP.LOCAL_TEE)
          uleb(out, ins.i)
          break
        case "Drop":
          out.push(OP.DROP)
          break
        case "Ret":
          out.push(OP.RETURN)
          break
        case "Trap":
          out.push(OP.UNREACHABLE)
          break
        case "Add": out.push(OP.I64_ADD); break
        case "Sub": out.push(OP.I64_SUB); break
        case "Mul": out.push(OP.I64_MUL); break
        case "DivU": out.push(OP.I64_DIV_U); break
        case "RemU": out.push(OP.I64_REM_U); break
        case "And": out.push(OP.I64_AND); break
        case "Or": out.push(OP.I64_OR); break
        case "Xor": out.push(OP.I64_XOR); break
        case "Shl": out.push(OP.I64_SHL); break
        case "ShrU": out.push(OP.I64_SHR_U); break
        case "Eq": out.push(OP.I64_EQ, OP.I64_EXTEND_I32_U); break
        case "LtU": out.push(OP.I64_LT_U, OP.I64_EXTEND_I32_U); break
        case "LeU": out.push(OP.I64_LE_U, OP.I64_EXTEND_I32_U); break
        case "TTag": out.push(OP.CALL); uleb(out, IMP_T_TAG); break
        case "TChild0": out.push(OP.CALL); uleb(out, IMP_T_CHILD0); break
        case "TChild1": out.push(OP.CALL); uleb(out, IMP_T_CHILD1); break
        case "TMkStem": out.push(OP.CALL); uleb(out, IMP_T_MK_STEM); break
        case "TMkFork": out.push(OP.CALL); uleb(out, IMP_T_MK_FORK); break
        case "TEq": out.push(OP.CALL); uleb(out, IMP_T_EQ); break
        case "TApply": out.push(OP.CALL); uleb(out, IMP_T_APPLY); break
        case "Call":
          out.push(OP.CALL)
          uleb(out, IMPORT_COUNT + callBase + ins.idx)
          break
        case "If": {
          // Convert top i64 word to i32 boolean (`x != 0` == `!(x == 0)`)
          out.push(OP.I64_EQZ, OP.I32_EQZ)
          const bt = seqDelta(ins.then, callBase) === 1 ? I64 : VOID
          out.push(OP.IF, bt)
          emitSeq(out, ins.then, callBase)
          if (ins.else.length > 0 || bt === I64) {
            out.push(OP.ELSE)
            emitSeq(out, ins.else, callBase)
          }
          out.push(OP.END)
          break
        }
        case "Block": {
          const bt = seqDelta(ins.body, callBase) === 1 ? I64 : VOID
          out.push(OP.BLOCK, bt)
          emitSeq(out, ins.body, callBase)
          out.push(OP.END)
          break
        }
        case "Loop": {
          const bt = seqDelta(ins.body, callBase) === 1 ? I64 : VOID
          out.push(OP.LOOP, bt)
          emitSeq(out, ins.body, callBase)
          out.push(OP.END)
          break
        }
        case "Br":
          out.push(OP.BR)
          uleb(out, ins.depth)
          break
        case "BrIf":
          out.push(OP.I64_EQZ, OP.I32_EQZ, OP.BR_IF)
          uleb(out, ins.depth)
          break
        case "Load":
        case "Store":
          throw new Error(`wasm-emit: memory op ${ins.op} not needed for pure WTModule`)
      }
    }
  }

  // Emit Code bodies first so all `TConst` strings are interned.
  const codeBodies: number[][] = []
  for (const { fn, callBase } of allFns) {
    const body: number[] = []
    if (fn.numLocals > 0) {
      uleb(body, 1) // 1 local declaration group
      uleb(body, fn.numLocals)
      body.push(I64)
    } else {
      uleb(body, 0)
    }
    emitSeq(body, fn.body, callBase)
    body.push(OP.END)
    codeBodies.push(body)
  }

  // Assemble WebAssembly 1.0 binary
  const out: number[] = [0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00]

  // Section 1: Type
  const secType: number[] = []
  uleb(secType, typeSigs.length)
  for (const sig of typeSigs) {
    secType.push(0x60)
    uleb(secType, sig.params.length)
    for (const p of sig.params) secType.push(p)
    uleb(secType, sig.results.length)
    for (const r of sig.results) secType.push(r)
  }
  section(out, 1, secType)

  // Section 2: Import
  const secImp: number[] = []
  uleb(secImp, impSpecs.length)
  for (let i = 0; i < impSpecs.length; i++) {
    strBytes(secImp, "env")
    strBytes(secImp, impSpecs[i].name)
    secImp.push(0x00) // func import
    uleb(secImp, impTypeIds[i])
  }
  section(out, 2, secImp)

  // Section 3: Function
  const secFn: number[] = []
  uleb(secFn, fnTypeIds.length)
  for (const tid of fnTypeIds) uleb(secFn, tid)
  section(out, 3, secFn)

  // Section 7: Export
  const secExp: number[] = []
  uleb(secExp, exportMap.length)
  for (const ex of exportMap) {
    strBytes(secExp, ex.name)
    secExp.push(0x00) // func export
    uleb(secExp, ex.funcIdx)
  }
  section(out, 7, secExp)

  // Section 10: Code
  const secCode: number[] = []
  uleb(secCode, codeBodies.length)
  for (const body of codeBodies) {
    uleb(secCode, body.length)
    for (let i = 0; i < body.length; i++) secCode.push(body[i])
  }
  section(out, 10, secCode)

  const exportsMeta: Record<string, { arity: number }> = {}
  for (const ex of exportMap) exportsMeta[ex.name] = { arity: ex.arity }

  return { bytes: new Uint8Array(out), tconsts, exports: exportsMeta }
}

/// Emit a single `WTModule` exporting `run`.
export function emitWasmModule(module: WModule): EmittedWasm {
  return emitMultiExportWasm([{ name: "run", module }])
}

export interface TreeWasmRuntime {
  call(name: string, ...args: number[]): number
  has(name: string): boolean
}

/// Instantiate a Flywheel-compiled tree-op WebAssembly binary directly over ANY Disp `Session<number>`.
export function instantiateTreeWasm(
  bytes: Uint8Array | ArrayBuffer,
  tconsts: readonly TreeConstEntry[],
  session: Session<number>,
): TreeWasmRuntime {
  const leafNum = session.leaf()
  const leafH = BigInt(leafNum)
  const constCache = new BigInt64Array(tconsts.length)
  for (let i = 0; i < tconsts.length; i++) {
    const entry = tconsts[i]
    const h =
      typeof entry === "string"
        ? session.loadTernary(entry)
        : loadTreeDag(session, entry, leafNum)
    constCache[i] = BigInt(h)
  }

  const env = {
    t_leaf: (): bigint => leafH,
    t_tag: (h: bigint): bigint => {
      const c = session.classify!(Number(h))
      return c.tag === "leaf" ? 0n : c.tag === "stem" ? 1n : 2n
    },
    t_child0: (h: bigint): bigint => {
      const c = session.classify!(Number(h))
      if (c.tag === "leaf") return leafH
      return BigInt(c.tag === "stem" ? c.child : c.left)
    },
    t_child1: (h: bigint): bigint => {
      const c = session.classify!(Number(h))
      if (c.tag === "fork") return BigInt(c.right)
      if (c.tag === "stem") return BigInt(c.child)
      return leafH
    },
    t_mk_stem: (h: bigint): bigint => BigInt(session.stem(Number(h))),
    t_mk_fork: (l: bigint, r: bigint): bigint => BigInt(session.fork(Number(l), Number(r))),
    t_eq: (a: bigint, b: bigint): bigint => (session.equal!(Number(a), Number(b)) ? 1n : 0n),
    t_apply: (f: bigint, x: bigint): bigint => BigInt(session.apply(Number(f), Number(x))),
    t_const: (idx: number): bigint => constCache[idx],
  }

  const mod = new WebAssembly.Module(bytes as BufferSource)
  const inst = new WebAssembly.Instance(mod, { env })
  const exports = inst.exports as Record<string, (...args: bigint[]) => bigint>

  return {
    has: (name: string) => typeof exports[name] === "function",
    call: (name: string, ...args: number[]): number => {
      const fn = exports[name]
      if (typeof fn !== "function") throw new Error(`tree-wasm: missing export '${name}'`)
      return Number(fn(...args.map(a => BigInt(a))))
    },
  }
}

/// Minimal hash-consed `Session<number>` tree arena for Flywheel WebAssembly runtimes and fallback evaluation.
/// Pass `{ reserveZero: true }` (or use `FallbackTreeArena`) when handles must be truthy (`leaf() === 1`).
export class CompactTreeArena implements Session<number> {
  readonly canonicalHandles = true
  private readonly leafHandle: number
  private tags: number[]
  private a: number[]
  private b: number[]
  private stemMap = new Map<number, number>()
  private forkMap = new Map<number, number>()
  private appMemo = new Map<number, number>()

  constructor(opts: { reserveZero?: boolean } = {}) {
    this.leafHandle = opts.reserveZero ? 1 : 0
    this.tags = opts.reserveZero ? [-1, 0] : [0]
    this.a = opts.reserveZero ? [0, 0] : [0]
    this.b = opts.reserveZero ? [0, 0] : [0]
  }

  leaf(): number {
    return this.leafHandle
  }

  stem(child: number): number {
    let h = this.stemMap.get(child)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(1)
      this.a.push(child)
      this.b.push(0)
      this.stemMap.set(child, h)
    }
    return h
  }

  fork(left: number, right: number): number {
    const key = left * 0x4000000 + right
    let h = this.forkMap.get(key)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(2)
      this.a.push(left)
      this.b.push(right)
      this.forkMap.set(key, h)
    }
    return h
  }

  classify(h: number): Classification<number> {
    const t = this.tags[h]
    if (t === 0) return { tag: "leaf" }
    if (t === 1) return { tag: "stem", child: this.a[h] }
    return { tag: "fork", left: this.a[h], right: this.b[h] }
  }

  equal(x: number, y: number): boolean {
    return x === y
  }

  apply(f: number, x: number): number {
    // Fast path for non-reducing or already-memoized applications.
    const tf0 = this.tags[f]
    if (tf0 === 0) return this.stem(x)
    if (tf0 === 1) return this.fork(this.a[f], x)
    const p0 = this.a[f]
    if (this.tags[p0] === 0) return this.b[f]
    const key0 = f * 0x4000000 + x
    const cached0 = this.appMemo.get(key0)
    if (cached0 !== undefined) return cached0

    // Iterative evaluation stack (prevents JS call-stack overflow on deep pure-Disp runs).
    // Ops: 0 = EVAL_APP(a1=f, a2=x), 1 = MEMO_SET(a1=key), 2 = APPLY_2, 3 = APPLY_RHS(a1=rhs)
    const ops: number[] = [0]
    const a1: number[] = [f]
    const a2: number[] = [x]
    const vals: number[] = []

    while (ops.length > 0) {
      const op = ops.pop()!
      const v1 = a1.pop()!
      const v2 = a2.pop()!
      if (op === 1) {
        if (this.appMemo.size >= 4_000_000) this.appMemo.clear()
        this.appMemo.set(v1, vals[vals.length - 1]!)
        continue
      }
      let cf: number
      let cx: number
      if (op === 0) {
        cf = v1
        cx = v2
      } else if (op === 2) {
        cx = vals.pop()!
        cf = vals.pop()!
      } else {
        cf = vals.pop()!
        cx = v1
      }
      const tf = this.tags[cf]
      if (tf === 0) {
        vals.push(this.stem(cx))
        continue
      }
      if (tf === 1) {
        vals.push(this.fork(this.a[cf], cx))
        continue
      }
      const p = this.a[cf]
      const q = this.b[cf]
      const tp = this.tags[p]
      if (tp === 0) {
        vals.push(q)
        continue
      }
      const key = cf * 0x4000000 + cx
      const cached = this.appMemo.get(key)
      if (cached !== undefined) {
        vals.push(cached)
        continue
      }
      if (tp === 1) {
        ops.push(1, 2, 0, 0)
        a1.push(key, 0, q, this.a[p])
        a2.push(0, 0, cx, cx)
      } else {
        const w = this.a[p]
        const y = this.b[p]
        const tx = this.tags[cx]
        if (tx === 0) {
          this.appMemo.set(key, w)
          vals.push(w)
        } else if (tx === 1) {
          ops.push(1, 0)
          a1.push(key, y)
          a2.push(0, this.a[cx])
        } else {
          ops.push(1, 3, 0)
          a1.push(key, this.b[cx], q)
          a2.push(0, 0, this.a[cx])
        }
      }
    }
    return vals[0]!
  }

  loadTernary(s: string): number {
    const stack: number[] = []
    for (let i = s.length - 1; i >= 0; i--) {
      const ch = s[i]
      if (ch === "0") stack.push(this.leafHandle)
      else if (ch === "1") stack.push(this.stem(stack.pop()!))
      else if (ch === "2") {
        const l = stack.pop()!
        const r = stack.pop()!
        stack.push(this.fork(l, r))
      }
    }
    if (stack.length !== 1) throw new Error(`CompactTreeArena: malformed ternary (${s.length})`)
    return stack[0]
  }

  dumpTernary(h: number): string {
    const out: string[] = []
    const stack: number[] = [h]
    while (stack.length > 0) {
      const x = stack.pop()!
      const t = this.tags[x]
      if (t === 0) out.push("0")
      else if (t === 1) {
        out.push("1")
        stack.push(this.a[x])
      } else {
        out.push("2")
        stack.push(this.b[x])
        stack.push(this.a[x])
      }
    }
    return out.join("")
  }

  stats(): EvalStats {
    return { steps: 0, uniqueNodes: this.tags.length }
  }

  dispose(): void {
    this.tags = this.leafHandle === 1 ? [-1, 0] : [0]
    this.a = this.leafHandle === 1 ? [0, 0] : [0]
    this.b = this.leafHandle === 1 ? [0, 0] : [0]
    this.stemMap.clear()
    this.forkMap.clear()
    this.appMemo.clear()
  }
}

/// Truthy-handle (`leaf() === 1`) fallback `Session<number>` arena for build scripts and tests
/// when the native `wasm_eval.node` addon is unavailable.
export class FallbackTreeArena extends CompactTreeArena {
  constructor() {
    super({ reserveZero: true })
  }
}
