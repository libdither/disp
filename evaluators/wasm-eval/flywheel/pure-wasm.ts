/// Pure-Disp Multi-File Wasm Compilation & Zero-Trust Structural Certification Bridge
/// (`evaluators/wasm-eval/flywheel/pure-wasm.ts`).
///
/// Compiles Disp source files to `WTModule` + `progHandle` purely through Disp's own:
///   - `lib/frontend/frontend.disp` (`ModArt` with transitive `art_core_map`)
///   - `lib/flywheel/core_extract.disp` (`core_extract_from_art_arity` -> `(rawFoMod, optFoMod, provenance)`)
///   - `lib/wasm/fo_compiler.disp` (`Fo.compile_mod_tce`, `Fo.verify_core_mod`, `Fo.verify_opt_mod`)
///   - `lib/frontend/bracket.disp` (`cir_core_to_tree` for zero-trust grounding)
///
/// Reuses process-cached Stage-1 `core_extract_from_art_arity` (native x86-64 when already
/// bootstrapped/requested, Cranelift Wasm-0 by default on `wasm-eval`, or interpreted Disp
/// fallback on non-native sessions) and DAG-shared frontend / cert-harness bundles so tests
/// stay fast and memory-bounded across sessions.

import { existsSync, readFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { CertKind } from "../../../src/core/provenance.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { encodeWasmProgram } from "../../../src/eval/wasm-ast.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { findMainCheckoutRoot } from "../../../src/eval/worktree.js"
import {
  createNativeFrontendFromExports,
  decodeList,
  decodeNat,
  decodePair,
  decodeStr,
  defaultFrontendCacheKey,
  encodeNat,
  encodeStr,
  loadNativeFrontend,
  runNativeFile,
  type NativeFrontendRuntime,
} from "../../../src/frontend/native_driver.js"
import {
  createX86Compiler,
  getX86BootstrapCacheKey,
  hashDispCacheKey,
  hasCachedX86Bootstrap,
  readX86DiskCacheJson,
  writeX86DiskCacheJson,
  x86CacheDir,
  x86CacheSchemaVersion,
  x86DiskCacheEnabled,
  type X86NativeCompiler,
} from "../../../src/x86/backend.js"
import {
  W,
  buildWModule,
  dumpTreeDag,
  instrCount,
  loadTreeDag,
  type TreeConstPayload,
  type WFunc,
  type WInstr,
  type WModule,
} from "./ast.js"
import {
  autoCompileDispFiles,
  encodeCoreExprToDisp,
  loadFoKernelCertHarness,
  verifyAutoCompiledDefStructural,
  type AutoCompiledDef,
  type FoExpr,
  type FoFunc,
  type FoKernelCertHarness,
  type FoModule,
} from "./auto-compile.js"

const DEFAULT_ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")

const HOT_FRONTEND_FNS = [
  "cir_core_to_tree",
  "abstract_face",
  "elab_expr_to_tree",
  "disp_lex",
  "parse_disp_source",
  "front_start_source",
  "front_step",
  "front_supply_module",
] as const

const HOT_FRONTEND_FILES = [
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/readback.disp",
  "lib/frontend/expr.disp",
  "lib/frontend/parse.disp",
  "lib/frontend/module.disp",
] as const

const PURE_WASM_SEED_FILES = [
  "lib/flywheel/core_extract.disp",
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/readback.disp",
  "lib/frontend/expr.disp",
  "lib/frontend/parse.disp",
  "lib/frontend/state.disp",
  "lib/frontend/module.disp",
  "lib/frontend/desugar.disp",
  "lib/frontend/desugar_mutual.disp",
  "lib/frontend/frontend.disp",
] as const

const PURE_CERT_HARNESS_SEED_FILES = [
  "core/kernel.lock.json",
  "lib/surface.disp",
  "lib/wasm/fo_compiler.disp",
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/wasm/isa.disp",
  "lib/wasm/eval.disp",
  "lib/wasm/u64.disp",
] as const

function hasWarmX86Bootstrap(repoRoot: string): boolean {
  if (hasCachedX86Bootstrap(repoRoot)) return true
  if (!x86DiskCacheEnabled() || process.env.DISP_VERIFY_REPLAY === "1") return false
  const key = getX86BootstrapCacheKey(repoRoot)
  return existsSync(join(x86CacheDir(repoRoot), `bootstrap-${key}.json`))
}

function readPureCacheWithMainFallback<T>(repoRoot: string, fileName: string): T | null {
  const local = readX86DiskCacheJson<T>(join(x86CacheDir(repoRoot), fileName))
  if (local !== null) return local
  const mainRoot = findMainCheckoutRoot(repoRoot)
  if (mainRoot) {
    return readX86DiskCacheJson<T>(join(x86CacheDir(mainRoot), fileName))
  }
  return null
}

function isWasmEvalSession(session: Session<number>): session is WasmEvalSession {
  return typeof (session as WasmEvalSession).registerWasmMorphism === "function"
}

function encodeOptArity(session: Session<number>, arity?: number): number {
  const sess = session as unknown as Session<Tree>
  if (arity === undefined) {
    return session.fork(encodeStr(sess, "None") as unknown as number, session.leaf())
  }
  return session.fork(
    encodeStr(sess, "Some") as unknown as number,
    encodeNat(sess, arity) as unknown as number,
  )
}

function makeFoDecoders(session: Session<number>) {
  const sess = session as unknown as Session<Tree>
  const tagCache = new Map<number, string>()
  const natCache = new Map<number, number>()
  const constCache = new Map<number, TreeConstPayload>()

  const pairOf = (h: number): [number, number] => {
    const c = session.classify!(h)
    if (c.tag !== "fork") throw new Error(`pure-wasm: expected fork pair, got ${c.tag}`)
    return [c.left, c.right]
  }
  const tagPair = (h: number): [string, number] => {
    const [tagH, argH] = pairOf(h)
    let tag = tagCache.get(tagH)
    if (tag === undefined) {
      tag = decodeStr(sess, tagH as unknown as Tree)
      tagCache.set(tagH, tag)
    }
    return [tag, argH]
  }
  const natOf = (h: number): number => {
    let n = natCache.get(h)
    if (n === undefined) {
      n = decodeNat(sess, h as unknown as Tree)
      natCache.set(h, n)
    }
    return n
  }
  const listOf = (h: number): number[] => {
    const out: number[] = []
    let cur = h
    while (true) {
      const c = session.classify!(cur)
      if (c.tag === "leaf") break
      if (c.tag !== "fork") throw new Error(`pure-wasm: expected list fork, got ${c.tag}`)
      out.push(c.left)
      cur = c.right
    }
    return out
  }
  const constOf = (h: number): TreeConstPayload => {
    let c = constCache.get(h)
    if (!c) {
      c = dumpTreeDag(session, h)
      constCache.set(h, c)
    }
    return c
  }

  return { pairOf, tagPair, natOf, listOf, constOf }
}

// ---- 1. Direct Disp `FoMod` -> `WModule` Compiler (bit-for-bit identical to `Fo.compile_mod_tce`)

/// Deterministically compile a Disp `FoMod` tree (`lib/wasm/fo_compiler.disp` / `core_extract.disp`)
/// directly to a TypeScript `WModule` (`WTModule`), preserving exact local slot assignments and
/// matching pure-Disp `Fo.compile_mod_tce(foModH)` instruction-for-instruction (`===`).
export function compileDispFoModToWasm(session: Session<number>, foModH: number): WModule {
  const { pairOf, tagPair, natOf, listOf, constOf } = makeFoDecoders(session)

  const hasTailSelf = (eH: number, selfIdx: number): boolean => {
    const [tag, arg] = tagPair(eH)
    if (tag === "Call") {
      const [fnIdxH] = pairOf(arg)
      return natOf(fnIdxH) === selfIdx
    }
    if (tag === "Let" || tag === "MemStore") {
      const [, rest] = pairOf(arg)
      const [, body] = pairOf(rest)
      return hasTailSelf(body, selfIdx)
    }
    if (tag === "If") {
      const [, rest] = pairOf(arg)
      const [th, el] = pairOf(rest)
      return hasTailSelf(th, selfIdx) || hasTailSelf(el, selfIdx)
    }
    if (tag === "Triage") {
      const [, r1] = pairOf(arg)
      const [, r2] = pairOf(r1)
      const [ol, r3] = pairOf(r2)
      const [os, of_] = pairOf(r3)
      return hasTailSelf(ol, selfIdx) || hasTailSelf(os, selfIdx) || hasTailSelf(of_, selfIdx)
    }
    return false
  }

  const pushBoolOfWord = (out: WInstr[]): void => {
    out.push(W.if([W.tleaf], [W.tleaf, W.tmkstem]))
  }

  const emitCond = (scratch: number, cH: number, out: WInstr[]): void => {
    const [tag, arg] = tagPair(cH)
    if (tag === "Eq") {
      const [a, b] = pairOf(arg)
      emitExpr(scratch, a, out)
      emitExpr(scratch, b, out)
      out.push(W.teq)
      return
    }
    if (tag === "IsTag") {
      const [kH, xH] = pairOf(arg)
      emitExpr(scratch, xH, out)
      out.push(W.ttag, W.const(natOf(kH)), W.bin("Eq"))
      return
    }
    if (tag === "Not") {
      emitExpr(scratch, arg, out)
      out.push(W.ttag)
      return
    }
    emitExpr(scratch, cH, out)
    out.push(W.ttag, W.const(0), W.bin("Eq"))
  }

  const emitExpr = (scratch: number, eH: number, out: WInstr[]): void => {
    const [tag, arg] = tagPair(eH)
    switch (tag) {
      case "Var":
        out.push(W.lget(natOf(arg)))
        return
      case "Leaf":
        out.push(W.tleaf)
        return
      case "Const":
        out.push(W.tconst(constOf(arg)))
        return
      case "Stem":
        emitExpr(scratch, arg, out)
        out.push(W.tmkstem)
        return
      case "Fork": {
        const [l, r] = pairOf(arg)
        emitExpr(scratch, l, out)
        emitExpr(scratch, r, out)
        out.push(W.tmkfork)
        return
      }
      case "Fst":
        emitExpr(scratch, arg, out)
        out.push(W.tchild0)
        return
      case "Snd":
        emitExpr(scratch, arg, out)
        out.push(
          W.ltee(scratch),
          W.ttag,
          W.const(2),
          W.bin("Eq"),
          W.if([W.lget(scratch), W.tchild1], [W.lget(scratch), W.tchild0]),
        )
        return
      case "Eq": {
        const [a, b] = pairOf(arg)
        emitExpr(scratch, a, out)
        emitExpr(scratch, b, out)
        out.push(W.teq)
        pushBoolOfWord(out)
        return
      }
      case "IsTag": {
        const [kH, xH] = pairOf(arg)
        emitExpr(scratch, xH, out)
        out.push(W.ttag, W.const(natOf(kH)), W.bin("Eq"))
        pushBoolOfWord(out)
        return
      }
      case "Not":
        emitExpr(scratch, arg, out)
        out.push(W.ttag)
        pushBoolOfWord(out)
        return
      case "If": {
        const [c, rest] = pairOf(arg)
        const [th, el] = pairOf(rest)
        emitCond(scratch, c, out)
        const thOut: WInstr[] = []
        const elOut: WInstr[] = []
        emitExpr(scratch, th, thOut)
        emitExpr(scratch, el, elOut)
        out.push(W.if(thOut, elOut))
        return
      }
      case "Triage": {
        const [sc, r1] = pairOf(arg)
        const [slotH, r2] = pairOf(r1)
        const [ol, r3] = pairOf(r2)
        const [os, of_] = pairOf(r3)
        const slot = natOf(slotH)
        emitExpr(scratch, sc, out)
        const olOut: WInstr[] = []
        emitExpr(scratch, ol, olOut)
        const osOut: WInstr[] = [W.lget(scratch), W.tchild0, W.lset(slot)]
        emitExpr(scratch, os, osOut)
        const ofOut: WInstr[] = [W.lget(scratch), W.tchild0, W.lset(slot), W.lget(scratch), W.tchild1, W.lset(slot + 1)]
        emitExpr(scratch, of_, ofOut)
        out.push(
          W.ltee(scratch),
          W.ttag,
          W.const(0),
          W.bin("Eq"),
          W.if(olOut, [W.lget(scratch), W.ttag, W.const(1), W.bin("Eq"), W.if(osOut, ofOut)]),
        )
        return
      }
      case "Let": {
        const [slotH, rest] = pairOf(arg)
        const [rhs, body] = pairOf(rest)
        emitExpr(scratch, rhs, out)
        out.push(W.lset(natOf(slotH)))
        emitExpr(scratch, body, out)
        return
      }
      case "Call": {
        const [fnIdxH, xsH] = pairOf(arg)
        for (const a of listOf(xsH)) emitExpr(scratch, a, out)
        out.push(W.call(natOf(fnIdxH)))
        return
      }
      case "Apply": {
        const [f, x] = pairOf(arg)
        emitExpr(scratch, f, out)
        emitExpr(scratch, x, out)
        out.push(W.tapply)
        return
      }
      default:
        out.push(W.trap)
    }
  }

  const emitTail = (
    selfIdx: number,
    arity: number,
    scratch: number,
    resSlot: number,
    tmpsStart: number,
    depth: number,
    eH: number,
    out: WInstr[],
  ): void => {
    const [tag, arg] = tagPair(eH)
    if (tag === "Call") {
      const [fnIdxH, xsH] = pairOf(arg)
      const fnIdx = natOf(fnIdxH)
      const xs = listOf(xsH)
      if (fnIdx === selfIdx && xs.length === arity) {
        for (let i = 0; i < arity; i++) {
          emitExpr(scratch, xs[i]!, out)
          out.push(W.lset(tmpsStart + i))
        }
        for (let i = 0; i < arity; i++) {
          out.push(W.lget(tmpsStart + i), W.lset(i))
        }
        out.push(W.br(depth))
        return
      }
    }
    if (tag === "Let") {
      const [slotH, rest] = pairOf(arg)
      const [rhs, body] = pairOf(rest)
      emitExpr(scratch, rhs, out)
      out.push(W.lset(natOf(slotH)))
      emitTail(selfIdx, arity, scratch, resSlot, tmpsStart, depth, body, out)
      return
    }
    if (tag === "If") {
      const [c, rest] = pairOf(arg)
      const [th, el] = pairOf(rest)
      emitCond(scratch, c, out)
      const thOut: WInstr[] = []
      const elOut: WInstr[] = []
      emitTail(selfIdx, arity, scratch, resSlot, tmpsStart, depth + 1, th, thOut)
      emitTail(selfIdx, arity, scratch, resSlot, tmpsStart, depth + 1, el, elOut)
      out.push(W.if(thOut, elOut))
      return
    }
    if (tag === "Triage") {
      const [sc, r1] = pairOf(arg)
      const [slotH, r2] = pairOf(r1)
      const [ol, r3] = pairOf(r2)
      const [os, of_] = pairOf(r3)
      const slot = natOf(slotH)
      emitExpr(scratch, sc, out)
      const olOut: WInstr[] = []
      emitTail(selfIdx, arity, scratch, resSlot, tmpsStart, depth + 1, ol, olOut)
      const osOut: WInstr[] = [W.lget(scratch), W.tchild0, W.lset(slot)]
      emitTail(selfIdx, arity, scratch, resSlot, tmpsStart, depth + 2, os, osOut)
      const ofOut: WInstr[] = [W.lget(scratch), W.tchild0, W.lset(slot), W.lget(scratch), W.tchild1, W.lset(slot + 1)]
      emitTail(selfIdx, arity, scratch, resSlot, tmpsStart, depth + 2, of_, ofOut)
      out.push(
        W.ltee(scratch),
        W.ttag,
        W.const(0),
        W.bin("Eq"),
        W.if(olOut, [W.lget(scratch), W.ttag, W.const(1), W.bin("Eq"), W.if(osOut, ofOut)]),
      )
      return
    }
    emitExpr(scratch, eH, out)
    out.push(W.lset(resSlot), W.br(depth + 1))
  }

  const [modTag, pay] = tagPair(foModH)
  if (modTag !== "FoMod") {
    throw new Error(`compileDispFoModToWasm: expected FoMod, got ${modTag}`)
  }
  const [fnsH, entryH] = pairOf(pay)
  const fnHandles = listOf(fnsH)
  const entry = natOf(entryH)

  const wfns: WFunc[] = fnHandles.map((fnH, idx) => {
    const [fnTag, fnPay] = tagPair(fnH)
    if (fnTag !== "FoFn") {
      throw new Error(`compileDispFoModToWasm: expected FoFn at index ${idx}, got ${fnTag}`)
    }
    const [hdrH, bodyH] = pairOf(fnPay)
    const [arH, nlH] = pairOf(hdrH)
    const arity = natOf(arH)
    const nl = natOf(nlH)
    const scratch = arity + nl
    if (hasTailSelf(bodyH, idx)) {
      const resSlot = scratch + 1
      const tmpsStart = resSlot + 1
      const totalLocals = nl + 2 + arity
      const body: WInstr[] = []
      for (let i = 0; i <= arity; i++) body.push(W.tleaf, W.lset(resSlot + i))
      const loopBody: WInstr[] = []
      emitTail(idx, arity, scratch, resSlot, tmpsStart, 0, bodyH, loopBody)
      body.push(W.block([W.loop(loopBody)]), W.lget(resSlot))
      return W.tfunc(arity, totalLocals, 0, body)
    }
    const body: WInstr[] = []
    emitExpr(scratch, bodyH, body)
    return W.tfunc(arity, nl + 1, 0, body)
  })
  return W.tmodule(wfns, entry)
}

// ---- 2. Disp `FoMod` Tree -> TS `FoModule` Decoder (for Layer-1 / F2 / algo-opt interop)

/// Decode a Disp `FoMod` tree handle into a TypeScript `FoModule` with fresh lexical local names
/// (safe even when `core_extract.disp` reuses numeric slots across `If` / `Triage` branches).
export function decodeDispFoMod(
  session: Session<number>,
  foModH: number,
  entryName = "entry",
): FoModule {
  const { pairOf, tagPair, natOf, listOf, constOf } = makeFoDecoders(session)

  const [modTag, pay] = tagPair(foModH)
  if (modTag !== "FoMod") {
    throw new Error(`decodeDispFoMod: expected FoMod, got ${modTag}`)
  }
  const [fnsH, entryH] = pairOf(pay)
  const fnHandles = listOf(fnsH)
  const entry = natOf(entryH)

  const fns: FoFunc[] = fnHandles.map((fnH, idx) => {
    const [fnTag, fnPay] = tagPair(fnH)
    if (fnTag !== "FoFn") {
      throw new Error(`decodeDispFoMod: expected FoFn at index ${idx}, got ${fnTag}`)
    }
    const [hdrH, bodyH] = pairOf(fnPay)
    const [arH] = pairOf(hdrH)
    const arity = natOf(arH)
    const params: string[] = []
    const env = new Map<number, string>()
    for (let i = 0; i < arity; i++) {
      const p = `p${i}`
      params.push(p)
      env.set(i, p)
    }
    let freshId = 0
    const fresh = (prefix: string) => `${prefix}_${freshId++}`

    const dec = (eH: number): FoExpr => {
      const [tag, arg] = tagPair(eH)
      switch (tag) {
        case "Var": {
          const slot = natOf(arg)
          return { tag: "var", name: env.get(slot) ?? `s${slot}` }
        }
        case "Leaf":
          return { tag: "leaf" }
        case "Const":
          return { tag: "const", ...constOf(arg) }
        case "Stem":
          return { tag: "stem", a: dec(arg) }
        case "Fork": {
          const [l, r] = pairOf(arg)
          return { tag: "fork", l: dec(l), r: dec(r) }
        }
        case "Fst":
          return { tag: "fst", x: dec(arg) }
        case "Snd":
          return { tag: "snd", x: dec(arg) }
        case "Eq": {
          const [a, b] = pairOf(arg)
          return { tag: "eq", a: dec(a), b: dec(b) }
        }
        case "IsTag": {
          const [kH, xH] = pairOf(arg)
          return { tag: "isTag", target: natOf(kH) as 0 | 1 | 2, x: dec(xH) }
        }
        case "Not":
          return { tag: "not", x: dec(arg) }
        case "If": {
          const [c, rest] = pairOf(arg)
          const [th, el] = pairOf(rest)
          return { tag: "if", cond: dec(c), then: dec(th), els: dec(el) }
        }
        case "Let": {
          const [slotH, rest] = pairOf(arg)
          const [rhs, body] = pairOf(rest)
          const slot = natOf(slotH)
          const nm = fresh(`v${slot}`)
          const val = dec(rhs)
          const prev = env.get(slot)
          env.set(slot, nm)
          const b = dec(body)
          if (prev === undefined) env.delete(slot)
          else env.set(slot, prev)
          return { tag: "let", name: nm, val, body: b }
        }
        case "Triage": {
          const [sc, r1] = pairOf(arg)
          const [slotH, r2] = pairOf(r1)
          const [ol, r3] = pairOf(r2)
          const [os, of_] = pairOf(r3)
          const slot = natOf(slotH)
          const scrut = dec(sc)
          const onLeaf = dec(ol)
          const stemVar = fresh(`st${slot}`)
          const forkL = fresh(`fl${slot}`)
          const forkR = fresh(`fr${slot + 1}`)
          const prev0 = env.get(slot)
          const prev1 = env.get(slot + 1)
          env.set(slot, stemVar)
          const onStem = dec(os)
          env.set(slot, forkL)
          env.set(slot + 1, forkR)
          const onFork = dec(of_)
          if (prev0 === undefined) env.delete(slot)
          else env.set(slot, prev0)
          if (prev1 === undefined) env.delete(slot + 1)
          else env.set(slot + 1, prev1)
          return { tag: "triage", scrut, onLeaf, stemVar, onStem, forkL, forkR, onFork }
        }
        case "Call": {
          const [fnIdxH, xsH] = pairOf(arg)
          return { tag: "call", fnIdx: natOf(fnIdxH), args: listOf(xsH).map(dec) }
        }
        case "Apply": {
          const [f, x] = pairOf(arg)
          return { tag: "apply", f: dec(f), x: dec(x) }
        }
        case "Trap":
          return { tag: "trap" }
        default:
          throw new Error(`decodeDispFoMod: unsupported FoExpr tag '${tag}'`)
      }
    }

    return {
      name: idx === entry ? entryName : `${entryName}__fn_${idx}`,
      params,
      body: dec(bodyH),
    }
  })

  return { fns, entry }
}

// ---- 3. Process-Cached Stage-1 Pure-Disp Extractor & Frontend Hydration

interface CachedPureRuntime {
  bundleDag: TreeConstPayload
  frontendExportNames: string[]
  coreExtractWasm: WModule
  coreExtractArity: number
  hotFrontendWasm: Array<{ name: string; arity: number; wasmModule: WModule }>
}

type CertifiedHarnessKey = "cirCoreToTreeFn" | "verifyCoreModFn" | "verifyOptModFn" | "compileModTceFn"

interface CertifiedHarnessViewMeta {
  key: CertifiedHarnessKey
  name: string
  arity: number
}

interface CachedPureCertHarness {
  bundleDag: TreeConstPayload
  keys: readonly (keyof Omit<FoKernelCertHarness, "session"> | "cirCoreToTreeFn")[]
  certifiedViews?: CertifiedHarnessViewMeta[]
}

interface DiskPureCertHarnessCache extends CachedPureCertHarness {
  version: string
  key: string
}

const PURE_RUNTIME_CACHE = new Map<string, CachedPureRuntime>()
const PURE_CERT_HARNESS_CACHE = new Map<string, CachedPureCertHarness>()

/// Clear all in-process pure-Disp Wasm extractor, frontend, and certification caches.
export function clearPureWasmCache(): void {
  PURE_RUNTIME_CACHE.clear()
  PURE_CERT_HARNESS_CACHE.clear()
}

interface DiskPureWasmCache extends CachedPureRuntime {
  version: string
  key: string
}

function encodeWInstrsForJson(instrs: readonly WInstr[]): unknown[] {
  return instrs.map(ins => {
    if (ins.op === "Const") return { op: "Const", v: ins.v.toString() }
    if (ins.op === "Block" || ins.op === "Loop") return { op: ins.op, body: encodeWInstrsForJson(ins.body) }
    if (ins.op === "If") return { op: "If", then: encodeWInstrsForJson(ins.then), else: encodeWInstrsForJson(ins.else) }
    return ins
  })
}

function encodeWModuleForJson(mod: WModule): unknown {
  return {
    ...mod,
    fns: mod.fns.map(fn => ({ ...fn, body: encodeWInstrsForJson(fn.body) })),
  }
}

function decodeWInstrsInPlace(instrs: WInstr[]): void {
  for (let i = 0; i < instrs.length; i++) {
    const ins = instrs[i] as unknown as Record<string, unknown>
    const op = ins.op
    if (op === "Const") {
      if (typeof ins.v === "string" || typeof ins.v === "number") {
        ins.v = BigInt(ins.v)
      }
    } else if (op === "Block" || op === "Loop") {
      decodeWInstrsInPlace(ins.body as WInstr[])
    } else if (op === "If") {
      decodeWInstrsInPlace(ins.then as WInstr[])
      decodeWInstrsInPlace(ins.else as WInstr[])
    }
  }
}

function decodeWModuleInPlace(mod: WModule): WModule {
  for (const fn of mod.fns) {
    decodeWInstrsInPlace(fn.body)
  }
  return mod
}

function getPureWasmCacheKey(repoRoot: string): string {
  return hashDispCacheKey(repoRoot, "pure-wasm", PURE_WASM_SEED_FILES, [
    HOT_FRONTEND_FNS.join(","),
    "core_extract_from_art_arity",
  ])
}

function loadPureRuntimeFromDisk(repoRoot: string): CachedPureRuntime | null {
  const cacheKey = getPureWasmCacheKey(repoRoot)
  const fileName = `pure-wasm-${cacheKey}.json`
  const parsed = readPureCacheWithMainFallback<DiskPureWasmCache>(repoRoot, fileName)
  if (
    !parsed
    || parsed.version !== x86CacheSchemaVersion()
    || parsed.key !== cacheKey
    || !parsed.bundleDag
    || !Array.isArray(parsed.frontendExportNames)
    || !parsed.coreExtractWasm
    || !Array.isArray(parsed.coreExtractWasm.fns)
    || typeof parsed.coreExtractArity !== "number"
    || !Array.isArray(parsed.hotFrontendWasm)
  ) {
    return null
  }
  try {
    decodeWModuleInPlace(parsed.coreExtractWasm)
    for (const hw of parsed.hotFrontendWasm) {
      decodeWModuleInPlace(hw.wasmModule)
    }
  } catch {
    return null
  }
  return {
    bundleDag: parsed.bundleDag,
    frontendExportNames: parsed.frontendExportNames,
    coreExtractWasm: parsed.coreExtractWasm,
    coreExtractArity: parsed.coreExtractArity,
    hotFrontendWasm: parsed.hotFrontendWasm,
  }
}

function savePureRuntimeToDisk(repoRoot: string, cached: CachedPureRuntime): void {
  const cacheKey = getPureWasmCacheKey(repoRoot)
  const filePath = join(x86CacheDir(repoRoot), `pure-wasm-${cacheKey}.json`)
  const payload = {
    version: x86CacheSchemaVersion(),
    key: cacheKey,
    bundleDag: cached.bundleDag,
    frontendExportNames: cached.frontendExportNames,
    coreExtractWasm: encodeWModuleForJson(cached.coreExtractWasm),
    coreExtractArity: cached.coreExtractArity,
    hotFrontendWasm: cached.hotFrontendWasm.map(hw => ({
      name: hw.name,
      arity: hw.arity,
      wasmModule: encodeWModuleForJson(hw.wasmModule),
    })),
  }
  writeX86DiskCacheJson(filePath, payload)
}

function getOrBuildPureRuntimeCache(repoRoot: string, forceCold = false): CachedPureRuntime {
  const key = resolve(repoRoot)
  const allowDisk = x86DiskCacheEnabled() && process.env.DISP_VERIFY_REPLAY !== "1"
  if (!forceCold) {
    const hit = PURE_RUNTIME_CACHE.get(key)
    if (hit) return hit
    if (allowDisk) {
      const diskHit = loadPureRuntimeFromDisk(key)
      if (diskHit) {
        PURE_RUNTIME_CACHE.set(key, diskHit)
        return diskHit
      }
    }
  }

  const boot = wasmEvalBackend.createSession()
  try {
    const bootSess = boot as unknown as Session<Tree>
    // 1. Compile Stage-1 `core_extract_from_art_arity` + 8 hot frontend functions to `WModule` ONCE per process
    const extPath = join(key, "lib/flywheel/core_extract.disp")
    const { compiled: extCompiled } = autoCompileDispFiles(boot, [extPath], {
      raw: true,
      filterNames: new Set(["core_extract_from_art_arity"]),
    })
    const extDef = extCompiled.find(c => c.name === "core_extract_from_art_arity")
    if (!extDef) throw new Error("pure-wasm: failed to bootstrap Stage-1 core_extract_from_art_arity")

    const hotPaths = HOT_FRONTEND_FILES.map(f => join(key, f))
    const { compiled: hotCompiled } = autoCompileDispFiles(boot, hotPaths, {
      raw: true,
      filterNames: new Set<string>(HOT_FRONTEND_FNS),
    })

    // 2. Parse `lib/frontend/frontend.disp` to collect all frontend export handles
    const barrelPath = join(key, "lib/frontend/frontend.disp")
    const feDecls = parseProgram(readFileSync(barrelPath, "utf-8"), barrelPath, { session: bootSess })
    const feExports = new Map<string, number>()
    for (const d of feDecls) {
      if (d.kind === "Def") feExports.set(d.name, d.tree as unknown as number)
    }

    // 3. Pack `[coreExtractHandle, ...hotHandles, ...feExportHandles]` into ONE shared DAG
    const frontendExportNames = [...feExports.keys()]
    const hotFrontendWasm = hotCompiled.map(c => ({
      name: c.name,
      arity: c.arity,
      wasmModule: c.wasmModule,
    }))
    const allHandles: number[] = [
      extDef.handle,
      ...hotCompiled.map(c => c.handle),
      ...frontendExportNames.map(nm => feExports.get(nm)!),
    ]
    let bundleList = boot.leaf()
    for (let i = allHandles.length - 1; i >= 0; i--) {
      bundleList = boot.fork(allHandles[i]!, bundleList)
    }
    const bundleDag = dumpTreeDag(boot, bundleList, 0)

    const cached: CachedPureRuntime = {
      bundleDag,
      frontendExportNames,
      coreExtractWasm: extDef.wasmModule,
      coreExtractArity: extDef.arity,
      hotFrontendWasm,
    }
    PURE_RUNTIME_CACHE.set(key, cached)
    if (allowDisk) {
      savePureRuntimeToDisk(key, cached)
    }
    return cached
  } finally {
    boot.dispose()
  }
}

interface HydratedPureRuntime {
  frontend: NativeFrontendRuntime
  coreExtractFn: number
  wasmAccelerated: boolean
}

const SESSION_PURE_RT = new WeakMap<Session<number>, HydratedPureRuntime>()

/// Hydrate the native Disp frontend (`lib/frontend/frontend.disp`) and pure-Disp extractor
/// (`lib/flywheel/core_extract.disp:core_extract_from_art_arity`) into `session`, reusing the
/// process- and disk-cached DAG + Stage-1 `WTModule` morphisms when `session` is a `WasmEvalSession`.
export function hydratePureWasmRuntime(
  session: Session<number>,
  repoRoot: string = DEFAULT_ROOT,
  opts: { existingFrontend?: NativeFrontendRuntime; forceCold?: boolean; skipCoreExtractWasm?: boolean } = {},
): HydratedPureRuntime {
  if (!opts.forceCold) {
    const prev = SESSION_PURE_RT.get(session)
    if (
      prev
      && (!opts.existingFrontend || prev.frontend === opts.existingFrontend)
      && (opts.skipCoreExtractWasm || prev.wasmAccelerated || !isWasmEvalSession(session) || session.strictKernel)
    ) {
      return prev
    }
  }

  const key = resolve(repoRoot)
  const sess = session as unknown as Session<Tree>

  if (wasmEvalAvailable() && isWasmEvalSession(session)) {
    const hydrate = (cached: CachedPureRuntime): HydratedPureRuntime => {
      const bundleH = loadTreeDag(session, cached.bundleDag, session.leaf())
      const allHandles = decodeList(sess, bundleH as unknown as Tree).map(t => t as unknown as number)
      const hotCount = cached.hotFrontendWasm.length
      if (allHandles.length !== 1 + hotCount + cached.frontendExportNames.length) {
        throw new Error("pure-wasm: cached bundle handle count mismatch")
      }
      const coreExtractFn = allHandles[0]!
      const hotHandles = allHandles.slice(1, 1 + hotCount)
      const feHandles = allHandles.slice(1 + hotCount)

      const preferX86Fe =
        !opts.existingFrontend
        && !session.strictKernel
        && Boolean(session.x86Supported?.())
        && hasWarmX86Bootstrap(key)
      let wasmAccelerated = false
      const accelerated: string[] = []
      if (!session.strictKernel) {
        if (!opts.skipCoreExtractWasm) {
          const ceProg = buildWModule(session, cached.coreExtractWasm)
          wasmAccelerated = session.registerWasmMorphism(coreExtractFn, ceProg, cached.coreExtractArity, "bounded-exhaustive")
        }
        if (!opts.existingFrontend && !preferX86Fe) {
          for (let i = 0; i < hotCount; i++) {
            const hw = cached.hotFrontendWasm[i]!
            const prog = buildWModule(session, hw.wasmModule)
            if (session.registerWasmMorphism(hotHandles[i]!, prog, hw.arity, "bounded-exhaustive")) {
              accelerated.push(hw.name)
            }
          }
        }
      }

      let frontend: NativeFrontendRuntime
      if (opts.existingFrontend) {
        frontend = opts.existingFrontend
      } else if (preferX86Fe) {
        frontend = loadNativeFrontend(sess, {
          accelerateX86: true,
          accelerateWasm: false,
          barrelPath: join(key, "lib/frontend/frontend.disp"),
        })
      } else {
        const exportsMap = new Map<string, Tree>()
        for (let i = 0; i < cached.frontendExportNames.length; i++) {
          exportsMap.set(cached.frontendExportNames[i]!, feHandles[i]! as unknown as Tree)
        }
        const feCacheKey = key === DEFAULT_ROOT ? defaultFrontendCacheKey(key) : null
        frontend = createNativeFrontendFromExports(sess, exportsMap, accelerated, feCacheKey)
      }

      return { frontend, coreExtractFn, wasmAccelerated }
    }

    let hydrated: HydratedPureRuntime
    try {
      hydrated = hydrate(getOrBuildPureRuntimeCache(key, Boolean(opts.forceCold)))
    } catch (err) {
      if (opts.forceCold) throw err
      PURE_RUNTIME_CACHE.delete(key)
      hydrated = hydrate(getOrBuildPureRuntimeCache(key, true))
    }
    SESSION_PURE_RT.set(session, hydrated)
    return hydrated
  }

  // Fallback for non-`wasm-eval` sessions (e.g. pure JS `TestTreeArena`): interpreted Disp only
  const frontend =
    opts.existingFrontend ??
    loadNativeFrontend(sess, { accelerateWasm: false, accelerateX86: false, barrelPath: join(key, "lib/frontend/frontend.disp") })
  const extPath = join(key, "lib/flywheel/core_extract.disp")
  const extDecls = parseProgram(
    `open use raw "${extPath}"\n_core_extract_arity := core_extract_from_art_arity\n`,
    join(key, "_pure_wasm_interp_ext.disp"),
    { session: sess },
  )
  const coreExtractFn = extDecls.find(
    (d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_core_extract_arity",
  )!.tree as unknown as number

  const hydrated: HydratedPureRuntime = { frontend, coreExtractFn, wasmAccelerated: false }
  if (!opts.existingFrontend) SESSION_PURE_RT.set(session, hydrated)
  return hydrated
}

// ---- 4. Zero-Trust Pure-Disp Wasm Structural Certification (`strictKernel: true`)

const CERT_HARNESS_KEYS = [
  "yesHandle",
  "compileModFn",
  "compileModTceFn",
  "evalModFn",
  "certifyCompilerFn",
  "certifyCoreLoweringFn",
  "certifyPassesFn",
  "certifyAllFn",
  "verifyCoreModFn",
  "verifyOptModFn",
  "certifyFn1",
  "certifyFn2",
  "certifyFn3",
  "certifyRec1",
  "certifyRec2",
  "certifyRecBool2",
  "certifyRecHo2",
  "certifyRec3",
  "certifyRecHo3",
  "certifyMod2",
  "certifyMod3",
  "certifyMod4",
  "certifyMod4P3",
  "cirCoreToTreeFn",
] as const

export interface PureWasmCertHarness {
  fo: FoKernelCertHarness
  cirCoreToTreeFn: number
}

let buildingCertViews = false

function getPureCertHarnessCacheKey(repoRoot: string): string {
  return hashDispCacheKey(repoRoot, "pure-cert-harness", PURE_CERT_HARNESS_SEED_FILES, [
    CERT_HARNESS_KEYS.join(","),
  ])
}

function hydratePureCertHarnessBundle(
  certSession: WasmEvalSession,
  cached: CachedPureCertHarness,
  allowRegisterCertified: boolean,
): PureWasmCertHarness | null {
  try {
    const bundleH = loadTreeDag(certSession, cached.bundleDag, certSession.leaf())
    const hs = decodeList(certSession as unknown as Session<Tree>, bundleH as unknown as Tree).map(
      t => t as unknown as number,
    )
    if (hs.length < cached.keys.length) return null
    const fo: Record<string, unknown> = { session: certSession }
    let cirCoreToTreeFn = 0
    for (let i = 0; i < cached.keys.length; i++) {
      const k = cached.keys[i]!
      if (k === "cirCoreToTreeFn") cirCoreToTreeFn = hs[i]!
      else fo[k] = hs[i]!
    }
    const harness: PureWasmCertHarness = {
      fo: fo as unknown as FoKernelCertHarness,
      cirCoreToTreeFn,
    }
    if (
      allowRegisterCertified
      && cached.certifiedViews
      && cached.certifiedViews.length > 0
      && hs.length === cached.keys.length + cached.certifiedViews.length
    ) {
      for (let i = 0; i < cached.certifiedViews.length; i++) {
        const v = cached.certifiedViews[i]!
        const specH = v.key === "cirCoreToTreeFn" ? cirCoreToTreeFn : harness.fo[v.key]
        const progH = hs[cached.keys.length + i]!
        certSession.registerWasmMorphism(specH, progH, v.arity, "kernel-certified")
      }
    }
    return harness
  } catch {
    return null
  }
}

/// Non-circularly certify pure-Disp Wasm-0 views for the structural certifier's own hot entrypoints
/// (`cir_core_to_tree`, `Fo.verify_opt_mod`, `Fo.compile_mod_tce`, `Fo.verify_core_mod`) under
/// `strictKernel: true`. Each view is verified BEFORE it is registered so no view ever participates
/// in certifying itself, and every CoreExpr handle is grounded via pure-Disp `cir_core_to_tree`.
function buildNonCircularCertifiedHarnessViews(
  certSession: WasmEvalSession,
  rawHarness: PureWasmCertHarness,
  repoRoot: string,
): { views: CertifiedHarnessViewMeta[]; progHandles: number[] } {
  const views: CertifiedHarnessViewMeta[] = []
  const progHandles: number[] = []
  if (buildingCertViews || !wasmEvalAvailable()) return { views, progHandles }

  buildingCertViews = true
  const compSess = wasmEvalBackend.createSession()
  try {
    const xferMemo = new Map<number, number>()
    const verifiedHandleCache = new Set<string>()
    const eq = (a: number, b: number) =>
      certSession.equal ? certSession.equal(a, b) : certSession.dumpTernary(a) === certSession.dumpTernary(b)

    // Step 1: Certify `cir_core_to_tree` with 0 morphisms registered (100% pure Tier-0!)
    const cirRes = pureCompileDispFiles(compSess, [join(repoRoot, "lib/frontend/bracket.disp")], {
      raw: true,
      filterNames: new Set(["cir_core_to_tree"]),
      repoRoot,
    })
    const cirDef = cirRes.compiled.find(c => c.name === "cir_core_to_tree")
    if (cirDef) {
      const cvCir = verifyPureWasmStructural(compSess, certSession, rawHarness, cirDef, {
        xferMemo,
        verifiedHandleCache,
      })
      const cEntryCir = xferMemo.get(cirDef.handle)
      if (cvCir.ok && cvCir.certKind === "kernel-certified" && cEntryCir !== undefined && eq(cEntryCir, rawHarness.cirCoreToTreeFn)) {
        const progH = buildWModule(certSession, cirDef.wasmModule)
        if (certSession.registerWasmMorphism(rawHarness.cirCoreToTreeFn, progH, cirDef.arity, "kernel-certified")) {
          views.push({ key: "cirCoreToTreeFn", name: cirDef.name, arity: cirDef.arity })
          progHandles.push(progH)
        }
      }
    }

    // Steps 2-4: Compile `Fo.verify_opt_mod`, `Fo.compile_mod_tce`, `Fo.verify_core_mod` and certify
    // each one non-circularly (BEFORE registering it) with pure-Disp `cir_core_to_tree` grounding +
    // `Fo.verify_core_mod` + `Fo.verify_opt_mod` + `Fo.compile_mod_tce` bit-for-bit equality!
    const foAuto = autoCompileDispFiles(compSess, [join(repoRoot, "lib/wasm/fo_compiler.disp")], {
      raw: false,
      filterNames: new Set(["Fo.verify_opt_mod", "Fo.compile_mod_tce", "Fo.verify_core_mod"]),
    })
    const autoByName = new Map(foAuto.compiled.map(c => [c.name, c]))
    const autoXfer = new Map<number, number>()
    const autoVerified = new Set<number>()
    const pureGrounded = new Set<number>()

    const verifyPureGround = (def: AutoCompiledDef): boolean => {
      const prov = def.provenance
      if (!prov) return false
      const entrySpec = prov.fnSpecs[prov.rawFoModule.entry]
      if (!entrySpec || entrySpec.kind !== "top") return false
      const checkOne = (srcH: number, cir: Parameters<typeof encodeCoreExprToDisp>[2]): boolean => {
        if (pureGrounded.has(srcH)) return true
        const dstH = autoXfer.get(srcH) ?? loadTreeDag(certSession, dumpTreeDag(compSess, srcH, 0), certSession.leaf())
        autoXfer.set(srcH, dstH)
        const cirH = encodeCoreExprToDisp(compSess, certSession, cir, autoXfer)
        const rebuilt = certSession.apply(rawHarness.cirCoreToTreeFn, cirH)
        if (!eq(rebuilt, dstH)) return false
        pureGrounded.add(srcH)
        return true
      }
      if (!checkOne(def.handle, entrySpec.cir)) return false
      for (const h of prov.usedHandles) {
        const info = foAuto.coreByHandle.get(h)
        if (!info || !checkOne(h, info.cir)) return false
      }
      return true
    }

    const ladder: ReadonlyArray<{ name: string; key: Exclude<CertifiedHarnessKey, "cirCoreToTreeFn"> }> = [
      { name: "Fo.verify_opt_mod", key: "verifyOptModFn" },
      { name: "Fo.compile_mod_tce", key: "compileModTceFn" },
      { name: "Fo.verify_core_mod", key: "verifyCoreModFn" },
    ]
    for (const { name, key } of ladder) {
      const def = autoByName.get(name)
      if (!def) continue
      if (!verifyPureGround(def)) continue
      const cv = verifyAutoCompiledDefStructural(
        compSess,
        certSession,
        rawHarness.fo,
        def,
        foAuto.coreByHandle,
        autoXfer,
        autoVerified,
      )
      if (!cv.ok) continue
      const expectedSpecH = rawHarness.fo[key]
      const cEntry = autoXfer.get(def.handle) ?? loadTreeDag(certSession, dumpTreeDag(compSess, def.handle, 0), certSession.leaf())
      if (!eq(cEntry, expectedSpecH)) continue
      const progH = buildWModule(certSession, def.wasmModule)
      if (certSession.registerWasmMorphism(expectedSpecH, progH, def.arity, "kernel-certified")) {
        views.push({ key, name: def.name, arity: def.arity })
        progHandles.push(progH)
      }
    }
  } catch {
    // Non-fatal: fall back to pure Tier-0 certifier if any optional view build fails
  } finally {
    compSess.dispose()
    buildingCertViews = false
  }
  return { views, progHandles }
}

/// Load `FoKernelCertHarness` (`lib/wasm/fo_compiler.disp`) + pure-Disp `cir_core_to_tree`
/// (`lib/frontend/bracket.disp`) into `certSession`, caching the DAG-shared bundle per process
/// and on disk (`.disp-cache/x86-bootstrap/pure-cert-harness-<sha>.json`).
export function loadPureWasmCertHarness(
  certSession: WasmEvalSession,
  repoRoot: string = DEFAULT_ROOT,
): PureWasmCertHarness {
  const key = resolve(repoRoot)
  const isReplay = process.env.DISP_VERIFY_REPLAY === "1"
  const allowAccel = !isReplay && process.env.DISP_CERT_HARNESS_ACCEL !== "0"
  const allowDisk = x86DiskCacheEnabled() && allowAccel

  if (!isReplay) {
    const memHit = PURE_CERT_HARNESS_CACHE.get(key)
    if (memHit) {
      const hydrated = hydratePureCertHarnessBundle(certSession, memHit, allowAccel)
      if (hydrated) return hydrated
    }
    if (allowDisk) {
      const cacheKey = getPureCertHarnessCacheKey(key)
      const fileName = `pure-cert-harness-${cacheKey}.json`
      const diskHit = readPureCacheWithMainFallback<DiskPureCertHarnessCache>(key, fileName)
      if (
        diskHit
        && diskHit.version === x86CacheSchemaVersion()
        && diskHit.key === cacheKey
        && diskHit.bundleDag
        && Array.isArray(diskHit.keys)
        && diskHit.keys.length === CERT_HARNESS_KEYS.length
      ) {
        const hydrated = hydratePureCertHarnessBundle(certSession, diskHit, allowAccel)
        if (hydrated) {
          PURE_CERT_HARNESS_CACHE.set(key, diskHit)
          return hydrated
        }
      }
    }
  }

  const fo = loadFoKernelCertHarness(certSession)
  const cirDecls = parseProgram(
    `open use raw "${join(key, "lib/frontend/bracket.disp")}"\n_cir_core_to_tree := cir_core_to_tree\n`,
    join(key, "_pure_wasm_cert_cir.disp"),
    { session: certSession as unknown as Session<Tree> },
  )
  const cirCoreToTreeFn = cirDecls.find(
    (d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_cir_core_to_tree",
  )!.tree as unknown as number

  const rawHarness: PureWasmCertHarness = { fo, cirCoreToTreeFn }
  const certified = allowAccel
    ? buildNonCircularCertifiedHarnessViews(certSession, rawHarness, key)
    : { views: [] as CertifiedHarnessViewMeta[], progHandles: [] as number[] }

  const baseHandles = CERT_HARNESS_KEYS.map(k => (k === "cirCoreToTreeFn" ? cirCoreToTreeFn : fo[k]))
  const allHandles = [...baseHandles, ...certified.progHandles]
  let listH = certSession.leaf()
  for (let i = allHandles.length - 1; i >= 0; i--) listH = certSession.fork(allHandles[i]!, listH)
  const cached: CachedPureCertHarness = {
    bundleDag: dumpTreeDag(certSession, listH, 0),
    keys: CERT_HARNESS_KEYS,
    ...(certified.views.length > 0 ? { certifiedViews: certified.views } : {}),
  }
  if (!isReplay) {
    PURE_CERT_HARNESS_CACHE.set(key, cached)
    if (allowDisk) {
      const cacheKey = getPureCertHarnessCacheKey(key)
      const filePath = join(x86CacheDir(key), `pure-cert-harness-${cacheKey}.json`)
      const payload: DiskPureCertHarnessCache = {
        version: x86CacheSchemaVersion(),
        key: cacheKey,
        ...cached,
      }
      writeX86DiskCacheJson(filePath, payload)
    }
  }
  return rawHarness
}

export interface PureWasmStructuralCertResult {
  ok: boolean
  stage:
    | "ok"
    | "malformed-provenance"
    | "cir-core-to-tree-mismatch"
    | "verify-core-mod"
    | "verify-opt-mod"
    | "compile-mod-tce-mismatch"
  certKind?: CertKind
  certName?: string
  ms: number
}

/// CompCert-style O(|AST|) zero-trust structural certification for any Wasm view produced by
/// pure-Disp `lib/flywheel/core_extract.disp` (ZERO TS `extractFoModule` or `coreToTree`!):
///   1. Re-verifies `cir_core_to_tree(entryCir) === entryHandle` and every `(h, cir)` in `known_map`.
///   2. Runs kernel-proved `Fo.verify_core_mod` (all 19 proved extraction rules).
///   3. Runs kernel-proved `Fo.verify_opt_mod` (all 6 proved FO_IR optimization rules).
///   4. Runs kernel-proved `Fo.compile_mod_tce(optFoModH)` and verifies bit-for-bit equality
///      (`===`) against `buildWModule(certSession, wasmModule)`!
export function verifyPureWasmStructural(
  compileSession: Session<number>,
  certSession: WasmEvalSession,
  harness: PureWasmCertHarness,
  def: {
    name: string
    handle: number
    rawFoModH: number
    optFoModH: number
    provenanceH: number
    wasmModule: WModule
  },
  opts: {
    xferMemo?: Map<number, number>
    verifiedHandleCache?: Set<string>
  } = {},
): PureWasmStructuralCertResult {
  const t0 = performance.now()
  const sameSession = (compileSession as unknown) === (certSession as unknown)
  const xferMemo = opts.xferMemo ?? new Map<number, number>()
  const verifiedCache = opts.verifiedHandleCache ?? new Set<string>()

  let cEntry: number
  let cRaw: number
  let cOpt: number
  let cProv: number
  if (sameSession) {
    cEntry = def.handle
    cRaw = def.rawFoModH
    cOpt = def.optFoModH
    cProv = def.provenanceH
    xferMemo.set(def.handle, cEntry)
    xferMemo.set(def.rawFoModH, cRaw)
    xferMemo.set(def.optFoModH, cOpt)
    xferMemo.set(def.provenanceH, cProv)
  } else {
    const m0 = xferMemo.get(def.handle)
    const m1 = xferMemo.get(def.rawFoModH)
    const m2 = xferMemo.get(def.optFoModH)
    const m3 = xferMemo.get(def.provenanceH)
    if (m0 !== undefined && m1 !== undefined && m2 !== undefined && m3 !== undefined) {
      cEntry = m0
      cRaw = m1
      cOpt = m2
      cProv = m3
    } else {
      // Pack all 4 handles into ONE shared 4-tuple DAG for a single dump/load pass!
      const packedSrc = compileSession.fork(
        compileSession.fork(def.handle, def.rawFoModH),
        compileSession.fork(def.optFoModH, def.provenanceH),
      )
      const packedDst = loadTreeDag(certSession, dumpTreeDag(compileSession, packedSrc, 0), certSession.leaf())
      const top = certSession.classify!(packedDst)
      if (top.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
      const left = certSession.classify!(top.left)
      const right = certSession.classify!(top.right)
      if (left.tag !== "fork" || right.tag !== "fork") {
        return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
      }
      cEntry = left.left
      cRaw = left.right
      cOpt = right.left
      cProv = right.right
      xferMemo.set(def.handle, cEntry)
      xferMemo.set(def.rawFoModH, cRaw)
      xferMemo.set(def.optFoModH, cOpt)
      xferMemo.set(def.provenanceH, cProv)
    }
  }

  const leaf = certSession.leaf()
  const eq = (a: number, b: number) =>
    certSession.equal ? certSession.equal(a, b) : certSession.dumpTernary(a) === certSession.dumpTernary(b)

  // Unpack `provenance = (known_map, (peer_table, (spec_table, (as_opt, (fn_specs, remap)))))`
  const p0 = certSession.classify!(cProv)
  if (p0.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  const knownMapH = p0.left
  const p1 = certSession.classify!(p0.right)
  if (p1.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  const peerTableH = p1.left
  const p2 = certSession.classify!(p1.right)
  if (p2.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  const specTableH = p2.left
  const p3 = certSession.classify!(p2.right)
  if (p3.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  const asOptH = p3.left
  const p4 = certSession.classify!(p3.right)
  if (p4.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  const fnSpecsH = p4.left
  const remapH = p4.right

  const cSess = certSession as unknown as Session<Tree>
  const verifyGrounded = (h: number, cir: number): boolean => {
    const cacheKey = `${h}:${cir}`
    if (verifiedCache.has(cacheKey)) return true
    const rebuilt = certSession.apply(harness.cirCoreToTreeFn, cir)
    if (!eq(rebuilt, h)) return false
    verifiedCache.add(cacheKey)
    return true
  }

  // 1. Zero-trust grounding via pure-Disp `cir_core_to_tree`
  const fnSpecsList = decodeList(cSess, fnSpecsH as unknown as Tree).map(x => x as unknown as number)
  if (fnSpecsList.length === 0) return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  const sp0 = certSession.classify!(fnSpecsList[0]!)
  if (sp0.tag !== "fork" || decodeStr(cSess, sp0.left as unknown as Tree) !== "Top") {
    return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  }
  const sp0Pay = certSession.classify!(sp0.right)
  if (sp0Pay.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
  if (!verifyGrounded(cEntry, sp0Pay.left)) {
    return { ok: false, stage: "cir-core-to-tree-mismatch", ms: performance.now() - t0 }
  }
  for (const kvT of decodeList(cSess, knownMapH as unknown as Tree)) {
    const kvc = certSession.classify!(kvT as unknown as number)
    if (kvc.tag !== "fork") return { ok: false, stage: "malformed-provenance", ms: performance.now() - t0 }
    if (!verifyGrounded(kvc.left, kvc.right)) {
      return { ok: false, stage: "cir-core-to-tree-mismatch", ms: performance.now() - t0 }
    }
  }

  // 2. Kernel-proved `Fo.verify_core_mod` (19 proved extraction rules)
  let vc = certSession.apply(harness.fo.verifyCoreModFn, knownMapH)
  vc = certSession.apply(vc, peerTableH)
  vc = certSession.apply(vc, specTableH)
  vc = certSession.apply(vc, asOptH)
  vc = certSession.apply(vc, fnSpecsH)
  vc = certSession.apply(vc, cRaw)
  if (!eq(vc, leaf)) {
    return { ok: false, stage: "verify-core-mod", ms: performance.now() - t0 }
  }

  // 3. Kernel-proved `Fo.verify_opt_mod` (6 proved FO_IR optimization rules)
  let vo = certSession.apply(harness.fo.verifyOptModFn, cRaw)
  vo = certSession.apply(vo, cOpt)
  vo = certSession.apply(vo, remapH)
  if (!eq(vo, leaf)) {
    return { ok: false, stage: "verify-opt-mod", ms: performance.now() - t0 }
  }

  // 4. Exact bit-for-bit `WTModule` equality: `Fo.compile_mod_tce(optFoModH) === buildWModule(wasmModule)`
  const dispProgH = certSession.apply(harness.fo.compileModTceFn, cOpt)
  const tsProgH = buildWModule(certSession, def.wasmModule)
  if (!eq(dispProgH, tsProgH)) {
    return { ok: false, stage: "compile-mod-tce-mismatch", ms: performance.now() - t0 }
  }

  return {
    ok: true,
    stage: "ok",
    certKind: "kernel-certified",
    certName: `Fo.certify_all + Fo.verify_core_mod + Fo.verify_opt_mod + Fo.compile_mod_tce(${def.name})`,
    ms: performance.now() - t0,
  }
}

// ---- 5. Main Pure-Disp Wasm Compilation Entrypoint (`pureCompileDispFiles`)

export interface PureCompiledDef {
  name: string
  sourcePath: string
  handle: number
  arity: number
  rawFoModH: number
  optFoModH: number
  provenanceH: number
  foModule: FoModule
  wasmModule: WModule
  progHandle: number
  ops: number
  extractMs: number
  compileMs: number
  extractorKind: "x86-64" | "wasm-0" | "interpreted"
  certResult?: PureWasmStructuralCertResult
  certKind?: CertKind
}

export interface PureCompileOpts {
  filterNames?: ReadonlySet<string>
  arities?: ReadonlyMap<string, number>
  raw?: boolean
  /** Run CompCert-style zero-trust structural certification under `strictKernel: true`. */
  certify?: boolean
  /** Optional `strictKernel: true` session for certification (created & disposed automatically if omitted). */
  certSession?: WasmEvalSession
  /** Optional pre-loaded `PureWasmCertHarness` to reuse across calls. */
  certHarness?: PureWasmCertHarness
  /** Optional shared `NativeFrontendRuntime` (preserves `moduleCache` across calls). */
  frontend?: NativeFrontendRuntime
  /** Optional pre-bootstrapped `X86NativeCompiler` to run `core_extract_from_art_arity` natively on x86-64. */
  x86Compiler?: X86NativeCompiler
  /** Override extractor tier (`"auto"` picks warm x86-64 -> Cranelift Wasm-0 -> interpreted Disp). */
  extractor?: "auto" | "x86" | "wasm" | "interpreted"
  /** Use pure-Disp `Fo.compile_mod_tce` directly to produce `progHandle` (still emits matching `wasmModule`). */
  compileViaDisp?: boolean
  repoRoot?: string
  xferMemo?: Map<number, number>
  verifiedHandleCache?: Set<string>
}

export interface PureCompileResult {
  compiled: PureCompiledDef[]
  skipped: string[]
  skippedReasons: Array<{ name: string; reason: string }>
  modArts: Map<string, number>
  frontend: NativeFrontendRuntime
}

/// Compile eligible first-order Disp exports from `filePaths` to `WTModule` + `progHandle`
/// purely via Disp's native frontend (`lib/frontend/frontend.disp`) and pure-Disp extractor
/// (`lib/flywheel/core_extract.disp:core_extract_from_art_arity`).
export function pureCompileDispFiles(
  session: Session<number>,
  filePaths: readonly string[],
  opts: PureCompileOpts = {},
): PureCompileResult {
  const repoRoot = resolve(opts.repoRoot ?? DEFAULT_ROOT)
  const raw = opts.raw ?? true
  const mode = opts.extractor ?? "auto"
  const isWasm = isWasmEvalSession(session)

  // Pick execution tier for pure-Disp `core_extract_from_art_arity`:
  //   - Explicit `x86Compiler` or `extractor: "x86"` or warm process/disk x86 bootstrap -> native x86-64 (0 Cranelift JITs!)
  //   - Otherwise on `wasm-eval` (unless `extractor: "interpreted"`) -> process/disk-cached Cranelift Wasm-0
  //   - Otherwise -> interpreted Disp fallback
  const useX86 =
    isWasm &&
    Boolean(session.x86Supported?.()) &&
    (Boolean(opts.x86Compiler) || mode === "x86" || (mode === "auto" && hasWarmX86Bootstrap(repoRoot)))
  const ownX86 = useX86 && !opts.x86Compiler ? createX86Compiler({ bootstrap: true, repoRoot }) : null
  const x86Compiler = useX86 ? (opts.x86Compiler ?? ownX86!) : null

  const sess = session as unknown as Session<Tree>
  const hydrated: HydratedPureRuntime = useX86
    ? {
        frontend:
          opts.frontend
          ?? loadNativeFrontend(sess, {
            accelerateX86: true,
            accelerateWasm: false,
            barrelPath: join(repoRoot, "lib/frontend/frontend.disp"),
          }),
        coreExtractFn: 0,
        wasmAccelerated: false,
      }
    : mode === "interpreted" && !opts.frontend
      ? (() => {
          const fe = loadNativeFrontend(sess, {
            accelerateWasm: false,
            accelerateX86: false,
            barrelPath: join(repoRoot, "lib/frontend/frontend.disp"),
          })
          const extPath = join(repoRoot, "lib/flywheel/core_extract.disp")
          const decls = parseProgram(
            `open use raw "${extPath}"\n_core_extract_arity := core_extract_from_art_arity\n`,
            join(repoRoot, "_pure_wasm_interp_only.disp"),
            { session: sess },
          )
          const fn = decls.find(
            (d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_core_extract_arity",
          )!.tree as unknown as number
          return { frontend: fe, coreExtractFn: fn, wasmAccelerated: false }
        })()
      : hydratePureWasmRuntime(session, repoRoot, { existingFrontend: opts.frontend, skipCoreExtractWasm: false })

  const frontend = hydrated.frontend

  let ownCertSess: WasmEvalSession | null = null
  let certSess: WasmEvalSession | null = opts.certSession ?? null
  let certHarness: PureWasmCertHarness | null = opts.certHarness ?? null
  if (opts.certify || opts.compileViaDisp) {
    if (!certSess) {
      if (isWasm && session.strictKernel) {
        certSess = session
      } else if (wasmEvalAvailable()) {
        ownCertSess = wasmEvalBackend.createSession({ strictKernel: true })
        certSess = ownCertSess
      } else {
        throw new Error("pureCompileDispFiles: certify/compileViaDisp requires wasm-eval")
      }
    }
    if (!certHarness) {
      certHarness = loadPureWasmCertHarness(certSess, repoRoot)
    }
  }

  const xferMemo = opts.xferMemo ?? new Map<number, number>()
  const verifiedHandleCache = opts.verifiedHandleCache ?? new Set<string>()
  const compiled: PureCompiledDef[] = []
  const skipped: string[] = []
  const skippedReasons: Array<{ name: string; reason: string }> = []
  const modArts = new Map<string, number>()
  const seen = new Set<string>()

  const runExtract = (
    artH: number,
    name: string,
    arity?: number,
  ):
    | { ok: true; rawFoModH: number; optFoModH: number; provenanceH: number; extractMs: number; kind: "x86-64" | "wasm-0" | "interpreted" }
    | { ok: false; error: string } => {
    if (x86Compiler && isWasm) {
      const r = x86Compiler.extractFromModArt(session, artH, name, arity)
      if (!r.ok) return r
      return { ...r, kind: x86Compiler.bootstrapped ? "x86-64" : "interpreted" }
    }
    const t0 = performance.now()
    const nmH = encodeStr(sess, name) as unknown as number
    const arH = encodeOptArity(session, arity)
    const resH = session.apply(session.apply(session.apply(hydrated.coreExtractFn, artH), nmH), arH)
    const top = session.classify!(resH)
    if (top.tag !== "fork") return { ok: false, error: "core_extract_from_art_arity did not return Ok/Err pair" }
    const tag = decodeStr(sess, top.left as unknown as Tree)
    if (tag !== "Ok") return { ok: false, error: decodeStr(sess, top.right as unknown as Tree) }
    const p1 = session.classify!(top.right)
    if (p1.tag !== "fork") return { ok: false, error: "malformed Ok payload from core_extract_from_art_arity" }
    const p2 = session.classify!(p1.right)
    if (p2.tag !== "fork") return { ok: false, error: "malformed (optFoMod, prov) payload" }
    return {
      ok: true,
      rawFoModH: p1.left,
      optFoModH: p2.left,
      provenanceH: p2.right,
      extractMs: performance.now() - t0,
      kind: hydrated.wasmAccelerated ? "wasm-0" : "interpreted",
    }
  }

  try {
    for (const filePath of filePaths) {
      const absPath = resolve(filePath)
      const modRes = runNativeFile(frontend, absPath, { raw })
      const artH = modRes.art as unknown as number
      modArts.set(absPath, artH)

      for (const [name, handleTree] of modRes.exports) {
        if (seen.has(name)) continue
        if (opts.filterNames && !opts.filterNames.has(name)) continue
        seen.add(name)

        const handle = handleTree as unknown as number
        const expArity = opts.arities?.get(name)
        const ext = runExtract(artH, name, expArity)
        if (!ext.ok) {
          skipped.push(name)
          skippedReasons.push({ name, reason: ext.error })
          continue
        }

        const tc0 = performance.now()
        const wasmModule = compileDispFoModToWasm(session, ext.optFoModH)
        const foModule = decodeDispFoMod(session, ext.optFoModH, name)
        let progHandle: number
        if (opts.compileViaDisp && certSess && certHarness) {
          const cOpt =
            (certSess as unknown) === (session as unknown)
              ? ext.optFoModH
              : loadTreeDag(certSess, dumpTreeDag(session, ext.optFoModH, 0), certSess.leaf())
          const dispProg = certSess.apply(certHarness.fo.compileModTceFn, cOpt)
          progHandle =
            (certSess as unknown) === (session as unknown)
              ? dispProg
              : loadTreeDag(session, dumpTreeDag(certSess, dispProg, 0), session.leaf())
        } else {
          progHandle = isWasm ? buildWModule(session, wasmModule) : encodeWasmProgram(session, wasmModule)
        }
        const ops = wasmModule.fns.reduce((n, f) => n + instrCount(f), 0)
        const compileMs = performance.now() - tc0

        const def: PureCompiledDef = {
          name,
          sourcePath: absPath,
          handle,
          arity: wasmModule.fns[wasmModule.entry]!.arity,
          rawFoModH: ext.rawFoModH,
          optFoModH: ext.optFoModH,
          provenanceH: ext.provenanceH,
          foModule,
          wasmModule,
          progHandle,
          ops,
          extractMs: ext.extractMs,
          compileMs,
          extractorKind: ext.kind,
        }

        if (opts.certify && certSess && certHarness) {
          const cert = verifyPureWasmStructural(session, certSess, certHarness, def, {
            xferMemo,
            verifiedHandleCache,
          })
          def.certResult = cert
          if (cert.ok && cert.certKind) def.certKind = cert.certKind
        }

        compiled.push(def)
      }
    }

    return { compiled, skipped, skippedReasons, modArts, frontend }
  } finally {
    ownCertSess?.dispose()
    ownX86?.dispose()
  }
}
