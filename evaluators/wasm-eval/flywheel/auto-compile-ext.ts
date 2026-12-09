/// Extensions to Disp's First-Order Auto-Compiler (`auto-compile-ext.ts`):
///
///   1. **Higher-Order Closure Specialization (`specializeHigherOrderFoModule`)**:
///      Eliminates `FoExpr.apply` (`WInstr.TApply`) bounce-backs to the tree reducer in higher-order
///      combinators (`List.map`, `List.filter`, `List.fold`, etc.) when specialized to a known
///      callback `FoFunc` (or multi-arg curried callback). Clones the combinator, strips the
///      function parameter, rewrites recursive self-calls, and lowers every `apply(var(f), arg)`
///      directly to a static `call(cbIdx, [arg])` (or inlined body)!
///
///   2. **Numeric / Byte / `v128` SIMD / Multithreaded Kernel Compiler (`compileNumericKernel`)**:
///      Extends auto-compilation beyond `u64` + `Tree` to `f64` math, byte-level (`Load8U`/`Store8`)
///      kernels, 2-wide `f64x2` SIMD vectorization, and multi-core `std::thread::scope` / Wasm Threads
///      (`0xfe` atomics) parallel loops!

import { mapU64Trees, type FoExpr, type FoFunc, type FoModule } from "./auto-compile.js"
import { W, type WFunc, type WInstr } from "./ast.js"

// ─── 1. Higher-Order Closure Specialization (Monomorphization) ───────────────

/// Count how many dynamic `FoExpr.apply` (`WInstr.TApply`) nodes remain in a `FoModule`.
export function countFoApplyNodes(mod: FoModule): number {
  let n = 0
  const walk = (e: FoExpr): void => {
    switch (e.tag) {
      case "apply":
        n++
        walk(e.f)
        walk(e.x)
        return
      case "stem": walk(e.a); return
      case "fork": walk(e.l); walk(e.r); return
      case "let": walk(e.val); walk(e.body); return
      case "if": walk(e.cond); walk(e.then); walk(e.els); return
      case "triage":
        walk(e.scrut); walk(e.onLeaf); walk(e.onStem); walk(e.onFork); return
      case "eq": walk(e.a); walk(e.b); return
      case "isTag": case "not": case "fst": case "snd":
        walk(e.x)
        return
      case "memLoad":
        walk(e.idx)
        return
      case "call": for (const a of e.args) walk(a); return
      case "memStore": walk(e.idx); walk(e.val); walk(e.body); return
      case "u64Nat": case "u64Word":
        mapU64Trees(e.expr, t => { walk(t); return t })
        return
      case "u64Bool":
        mapU64Trees(e.expr.a, t => { walk(t); return t })
        mapU64Trees(e.expr.b, t => { walk(t); return t })
        return
      default: return
    }
  }
  for (const fn of mod.fns) walk(fn.body)
  return n
}

function mapFoExpr(e: FoExpr, fn: (sub: FoExpr) => FoExpr): FoExpr {
  switch (e.tag) {
    case "var": case "leaf": case "const": case "trap": return fn(e)
    case "stem": return fn({ tag: "stem", a: mapFoExpr(e.a, fn) })
    case "fork": return fn({ tag: "fork", l: mapFoExpr(e.l, fn), r: mapFoExpr(e.r, fn) })
    case "let": return fn({ tag: "let", name: e.name, val: mapFoExpr(e.val, fn), body: mapFoExpr(e.body, fn) })
    case "if": return fn({ tag: "if", cond: mapFoExpr(e.cond, fn), then: mapFoExpr(e.then, fn), els: mapFoExpr(e.els, fn) })
    case "triage":
      return fn({
        ...e,
        scrut: mapFoExpr(e.scrut, fn),
        onLeaf: mapFoExpr(e.onLeaf, fn),
        onStem: mapFoExpr(e.onStem, fn),
        onFork: mapFoExpr(e.onFork, fn),
      })
    case "eq": return fn({ tag: "eq", a: mapFoExpr(e.a, fn), b: mapFoExpr(e.b, fn) })
    case "isTag": return fn({ tag: "isTag", target: e.target, x: mapFoExpr(e.x, fn) })
    case "not": return fn({ tag: "not", x: mapFoExpr(e.x, fn) })
    case "fst": return fn({ tag: "fst", x: mapFoExpr(e.x, fn) })
    case "snd": return fn({ tag: "snd", x: mapFoExpr(e.x, fn) })
    case "call": return fn({ tag: "call", fnIdx: e.fnIdx, args: e.args.map(a => mapFoExpr(a, fn)) })
    case "apply": return fn({ tag: "apply", f: mapFoExpr(e.f, fn), x: mapFoExpr(e.x, fn) })
    case "memLoad": return fn({ tag: "memLoad", idx: mapFoExpr(e.idx, fn) })
    case "memStore": return fn({ tag: "memStore", idx: mapFoExpr(e.idx, fn), val: mapFoExpr(e.val, fn), body: mapFoExpr(e.body, fn) })
    case "u64Nat": return fn({ tag: "u64Nat", expr: mapU64Trees(e.expr, t => mapFoExpr(t, fn)) })
    case "u64Word": return fn({ tag: "u64Word", expr: mapU64Trees(e.expr, t => mapFoExpr(t, fn)) })
    case "u64Bool":
      return fn({
        tag: "u64Bool",
        expr: {
          ...e.expr,
          a: mapU64Trees(e.expr.a, t => mapFoExpr(t, fn)),
          b: mapU64Trees(e.expr.b, t => mapFoExpr(t, fn)),
        },
      })
  }
}

/// Unwrap curried application chains `apply(apply(var(f), a1), a2)` -> `{ fnVar: f, args: [a1, a2] }`.
function unwrapCurriedApply(e: FoExpr): { fnVar: string; args: FoExpr[] } | null {
  const args: FoExpr[] = []
  let cur: FoExpr = e
  while (cur.tag === "apply") {
    args.push(cur.x)
    cur = cur.f
  }
  if (cur.tag === "var" && args.length > 0) {
    args.reverse()
    return { fnVar: cur.name, args }
  }
  return null
}

export interface SpecializationResult {
  module: FoModule
  appliesBefore: number
  appliesAfter: number
  eliminated: number
}

/// Specialize a higher-order `FoModule` (such as `List.map(f, xs)` or `List.fold(f, acc, xs)`)
/// by binding parameter index `fnParamIdx` of the entry function to a concrete `callback: FoFunc`!
///
/// Rewrites every saturated `apply(...apply(var(f), a1)..., ak)` into a direct static
/// `call(cbIdx, [a1, ..., ak])`, strips `f` from the entry function's parameter list and recursive
/// self-calls, and eliminates `WInstr.TApply` bounce-backs to the tree reducer!
export function specializeHigherOrderFoModule(
  hoMod: FoModule,
  fnParamIdx: number,
  callback: FoFunc,
): SpecializationResult {
  const appliesBefore = countFoApplyNodes(hoMod)
  const entryIdx = hoMod.entry
  const origEntry = hoMod.fns[entryIdx]
  if (!origEntry || fnParamIdx < 0 || fnParamIdx >= origEntry.params.length) {
    throw new Error(`specializeHigherOrderFoModule: invalid fnParamIdx ${fnParamIdx}`)
  }
  const fnParamName = origEntry.params[fnParamIdx]!
  const cbArity = callback.params.length
  const cbIdx = hoMod.fns.length

  // First rewrite curried apply chains top-down so 2-arg folds `apply(apply(f, acc), x)`
  // collapse into one `call(cbIdx, [acc, x])` rather than leaving an outer `apply`.
  const rewriteExpr = (e: FoExpr): FoExpr => {
    const curried = unwrapCurriedApply(e)
    if (curried && curried.fnVar === fnParamName && curried.args.length === cbArity) {
      return { tag: "call", fnIdx: cbIdx, args: curried.args.map(rewriteExpr) }
    }
    if (e.tag === "call" && e.fnIdx === entryIdx && e.args.length === origEntry.params.length) {
      const argAtParam = e.args[fnParamIdx]
      if (argAtParam && argAtParam.tag === "var" && argAtParam.name === fnParamName) {
        const stripped = e.args.filter((_, i) => i !== fnParamIdx).map(rewriteExpr)
        return { tag: "call", fnIdx: entryIdx, args: stripped }
      }
    }
    switch (e.tag) {
      case "var": case "leaf": case "const": case "trap": return e
      case "stem": return { tag: "stem", a: rewriteExpr(e.a) }
      case "fork": return { tag: "fork", l: rewriteExpr(e.l), r: rewriteExpr(e.r) }
      case "let":
        return {
          tag: "let",
          name: e.name,
          val: rewriteExpr(e.val),
          body: e.name === fnParamName ? e.body : rewriteExpr(e.body),
        }
      case "if":
        return { tag: "if", cond: rewriteExpr(e.cond), then: rewriteExpr(e.then), els: rewriteExpr(e.els) }
      case "triage":
        return {
          ...e,
          scrut: rewriteExpr(e.scrut),
          onLeaf: rewriteExpr(e.onLeaf),
          onStem: e.stemVar === fnParamName ? e.onStem : rewriteExpr(e.onStem),
          onFork: e.forkL === fnParamName || e.forkR === fnParamName ? e.onFork : rewriteExpr(e.onFork),
        }
      case "eq": return { tag: "eq", a: rewriteExpr(e.a), b: rewriteExpr(e.b) }
      case "isTag": return { tag: "isTag", target: e.target, x: rewriteExpr(e.x) }
      case "not": return { tag: "not", x: rewriteExpr(e.x) }
      case "fst": return { tag: "fst", x: rewriteExpr(e.x) }
      case "snd": return { tag: "snd", x: rewriteExpr(e.x) }
      case "call": return { tag: "call", fnIdx: e.fnIdx, args: e.args.map(rewriteExpr) }
      case "apply": return { tag: "apply", f: rewriteExpr(e.f), x: rewriteExpr(e.x) }
      case "memLoad": return { tag: "memLoad", idx: rewriteExpr(e.idx) }
      case "memStore": return { tag: "memStore", idx: rewriteExpr(e.idx), val: rewriteExpr(e.val), body: rewriteExpr(e.body) }
      case "u64Nat": return { tag: "u64Nat", expr: mapU64Trees(e.expr, rewriteExpr) }
      case "u64Word": return { tag: "u64Word", expr: mapU64Trees(e.expr, rewriteExpr) }
      case "u64Bool":
        return {
          tag: "u64Bool",
          expr: {
            ...e.expr,
            a: mapU64Trees(e.expr.a, rewriteExpr),
            b: mapU64Trees(e.expr.b, rewriteExpr),
          },
        }
    }
  }

  const newFns = hoMod.fns.map((fn, idx) =>
    idx === entryIdx
      ? {
          ...fn,
          name: `${fn.name}_spec_${callback.name}`,
          params: fn.params.filter((_, i) => i !== fnParamIdx),
          body: rewriteExpr(fn.body),
        }
      : fn,
  )
  newFns.push(callback)

  const specialized: FoModule = {
    fns: newFns,
    entry: entryIdx,
    memWords: hoMod.memWords,
  }
  const appliesAfter = countFoApplyNodes(specialized)
  return {
    module: specialized,
    appliesBefore,
    appliesAfter,
    eliminated: Math.max(0, appliesBefore - appliesAfter),
  }
}

// ─── 2. Numeric / Byte / v128 SIMD / Multithreaded Kernel Compiler ───────────

export type NumericOp = "add" | "sub" | "mul" | "div"

export type NumericKernelSpec =
  /// Elementwise `out[i] = a[i] op b[i]` over `f64` arrays in linear memory (`outOff`, `aOff`, `bOff`).
  | { kind: "f64_zip"; op: NumericOp; len: number; aOff: number; bOff: number; outOff: number }
  /// Dot product `sum(a[i] * b[i])` over `f64` arrays in linear memory.
  | { kind: "f64_dot"; len: number; aOff: number; bOff: number }
  /// Byte-level transform `outByte[i] = (inByte[i] ^ xorMask) & 0xff` using `Load8U`/`Store8`.
  | { kind: "byte_xor"; lenBytes: number; inByteOff: number; outByteOff: number; xorMask: number }

export type NumericLoweringMode = "scalar" | "simd" | "mt_simd"

function f64ScalarBin(op: NumericOp): WInstr {
  switch (op) {
    case "add": return W.bin("FAdd")
    case "sub": return W.bin("FSub")
    case "mul": return W.bin("FMul")
    case "div": return W.bin("FDiv")
  }
}

function f64SimdBin(op: NumericOp, dst: number, a: number, b: number): WInstr {
  switch (op) {
    case "add": return W.vbin("VF64Add", dst, a, b)
    case "sub": return W.vbin("VF64Sub", dst, a, b)
    case "mul": return W.vbin("VF64Mul", dst, a, b)
    case "div": return W.vbin("VF64Div", dst, a, b)
  }
}

/// Automatically compile a high-level `NumericKernelSpec` (`f64`, byte memory, `v128` SIMD,
/// and `0xfe` multithreaded parallel loops) into a runnable Wasm-0/1 `WFunc`.
export function compileNumericKernel(
  spec: NumericKernelSpec,
  mode: NumericLoweringMode = "simd",
): WFunc {
  if (spec.kind === "f64_zip") {
    const memWords = Math.max(spec.aOff, spec.bOff, spec.outOff) + spec.len + 4
    if (mode === "scalar") {
      // Args: (N=0), Locals: 1=i
      return W.func(1, 1, memWords, [
        W.const(0), W.lset(1),
        W.block([
          W.loop([
            W.lget(1), W.lget(0), W.bin("LtU"),
            W.if([], [W.br(2)]),
            W.const(spec.outOff), W.lget(1), W.bin("Add"),
            W.const(spec.aOff), W.lget(1), W.bin("Add"), W.load(0),
            W.const(spec.bOff), W.lget(1), W.bin("Add"), W.load(0),
            f64ScalarBin(spec.op),
            W.store(0),
            W.lget(1), W.const(1), W.bin("Add"), W.lset(1),
            W.br(0),
          ]),
        ]),
        W.const(0),
      ])
    }
    if (mode === "simd") {
      // 2-wide f64x2 vectorized loop with scalar remainder. Args: (N=0), Locals: 1=i
      return W.func(1, 1, memWords, [
        W.const(0), W.lset(1),
        W.block([
          W.loop([
            W.lget(1), W.const(1), W.bin("Add"), W.lget(0), W.bin("LtU"),
            W.if([], [W.br(2)]),
            W.const(spec.aOff), W.lget(1), W.bin("Add"), W.vload(0, 0),
            W.const(spec.bOff), W.lget(1), W.bin("Add"), W.vload(1, 0),
            f64SimdBin(spec.op, 0, 0, 1),
            W.const(spec.outOff), W.lget(1), W.bin("Add"), W.vstore(0, 0),
            W.lget(1), W.const(2), W.bin("Add"), W.lset(1),
            W.br(0),
          ]),
        ]),
        W.lget(1), W.lget(0), W.bin("LtU"),
        W.if([
          W.const(spec.outOff), W.lget(1), W.bin("Add"),
          W.const(spec.aOff), W.lget(1), W.bin("Add"), W.load(0),
          W.const(spec.bOff), W.lget(1), W.bin("Add"), W.load(0),
          f64ScalarBin(spec.op),
          W.store(0),
        ], []),
        W.const(0),
      ])
    }
    // `mt_simd`: Args: (tid=0, numThreads=1, N=2), Locals: 3=i, 4=stride
    // Each thread processes disjoint 2-wide f64x2 stripes `i = tid*2, tid*2 + numThreads*2, ...`
    return W.func(3, 2, memWords, [
      W.lget(1), W.const(2), W.bin("Mul"), W.lset(4),
      W.lget(0), W.const(2), W.bin("Mul"), W.lset(3),
      W.block([
        W.loop([
          W.lget(3), W.const(1), W.bin("Add"), W.lget(2), W.bin("LtU"),
          W.if([], [W.br(2)]),
          W.const(spec.aOff), W.lget(3), W.bin("Add"), W.vload(0, 0),
          W.const(spec.bOff), W.lget(3), W.bin("Add"), W.vload(1, 0),
          f64SimdBin(spec.op, 0, 0, 1),
          W.const(spec.outOff), W.lget(3), W.bin("Add"), W.vstore(0, 0),
          W.lget(3), W.lget(4), W.bin("Add"), W.lset(3),
          W.br(0),
        ]),
      ]),
      // Thread 0 handles any odd tail element
      W.lget(0), W.const(0), W.bin("Eq"),
      W.if([
        W.lget(2), W.const(1), W.bin("And"),
        W.if([
          W.lget(2), W.const(1), W.bin("Sub"), W.lset(3),
          W.const(spec.outOff), W.lget(3), W.bin("Add"),
          W.const(spec.aOff), W.lget(3), W.bin("Add"), W.load(0),
          W.const(spec.bOff), W.lget(3), W.bin("Add"), W.load(0),
          f64ScalarBin(spec.op),
          W.store(0),
        ], []),
      ], []),
      W.const(0),
    ])
  }

  if (spec.kind === "f64_dot") {
    const memWords = Math.max(spec.aOff, spec.bOff) + spec.len + 4
    if (mode === "scalar") {
      // Args: (N=0), Locals: 1=i, 2=acc
      return W.func(1, 2, memWords, [
        W.f64(0.0), W.lset(2),
        W.const(0), W.lset(1),
        W.block([
          W.loop([
            W.lget(1), W.lget(0), W.bin("LtU"),
            W.if([], [W.br(2)]),
            W.lget(2),
            W.const(spec.aOff), W.lget(1), W.bin("Add"), W.load(0),
            W.const(spec.bOff), W.lget(1), W.bin("Add"), W.load(0),
            W.bin("FMul"), W.bin("FAdd"), W.lset(2),
            W.lget(1), W.const(1), W.bin("Add"), W.lset(1),
            W.br(0),
          ]),
        ]),
        W.lget(2),
      ])
    }
    // 2-wide f64x2 SIMD dot product
    return W.func(1, 2, memWords, [
      W.f64(0.0), W.vsplatF64(0),
      W.const(0), W.lset(1),
      W.block([
        W.loop([
          W.lget(1), W.const(1), W.bin("Add"), W.lget(0), W.bin("LtU"),
          W.if([], [W.br(2)]),
          W.const(spec.aOff), W.lget(1), W.bin("Add"), W.vload(1, 0),
          W.const(spec.bOff), W.lget(1), W.bin("Add"), W.vload(2, 0),
          W.vbin("VF64Mul", 1, 1, 2),
          W.vbin("VF64Add", 0, 0, 1),
          W.lget(1), W.const(2), W.bin("Add"), W.lset(1),
          W.br(0),
        ]),
      ]),
      W.vextractF64(0, 0), W.vextractF64(0, 1), W.bin("FAdd"), W.lset(2),
      W.lget(1), W.lget(0), W.bin("LtU"),
      W.if([
        W.lget(2),
        W.const(spec.aOff), W.lget(1), W.bin("Add"), W.load(0),
        W.const(spec.bOff), W.lget(1), W.bin("Add"), W.load(0),
        W.bin("FMul"), W.bin("FAdd"), W.lset(2),
      ], []),
      W.lget(2),
    ])
  }

  // `byte_xor`: uses Load8U / Store8 (and returns byte checksum)
  const memWords = Math.ceil((Math.max(spec.inByteOff, spec.outByteOff) + spec.lenBytes) / 8) + 4
  return W.func(1, 2, memWords, [
    W.const(0), W.lset(1),
    W.const(0), W.lset(2),
    W.block([
      W.loop([
        W.lget(1), W.lget(0), W.bin("LtU"),
        W.if([], [W.br(2)]),
        W.const(spec.outByteOff), W.lget(1), W.bin("Add"),
        W.const(spec.inByteOff), W.lget(1), W.bin("Add"), W.load8u(0),
        W.const(spec.xorMask & 0xff), W.bin("Xor"),
        W.ltee(2),
        W.store8(0),
        W.lget(1), W.const(1), W.bin("Add"), W.lset(1),
        W.br(0),
      ]),
    ]),
    W.lget(2),
  ])
}
