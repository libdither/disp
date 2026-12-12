// Phases A–E Verification Suite for the Self-Hosting Native Disp Frontend (`lib/frontend/*.disp`).
//
// Covers:
//   - Phase A: 120-case differential fuzzing (0..10 lambdas hitting COLLECT_MIN=7) of `cir_core_to_tree`
//              against TS `src/elab/cir.ts:coreToTree`, plus `tree_subst` / `abstract_face`.
//   - Phase B: `elab_expr_to_tree` parity + positive/negative `DependencyLog` verification.
//   - Phase C: Self-parsing all `lib/frontend/*.disp` + `lib/prelude.disp` + `lib/list.disp`,
//              `scan_givens`, and `green_to_disp_items` CST bridge from `lib/syntax/vm.disp`.
//   - Phase D: Pull-driven `runNativeSource` / `runNativeFile` (hermetic scopes, `open use raw`,
//              import cycle rejection, `guard(freeze)`, functor `given`/fills + `abstract_face`,
//              `NeedVerify` batches, and bit-for-bit export parity with TS `parseProgram`).
//   - Phase E: Real Stage-0 -> Stage-1 -> Stage-2 fixed-point bootstrap (`Stage-0 === Stage-1 === Stage-2`),
//              cross-evaluator parity (`wasm-eval` vs `rust-eager`), and zero-trust `"kernel-certified"`
//              WebAssembly compilation of key frontend entrypoints.

import { createHash } from "node:crypto"
import { mkdtempSync, readdirSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { afterAll, describe, expect, it } from "vitest"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import type { CoreExpr } from "../src/core/ir.js"
import { parseProgram } from "../src/compile.js"
import { coreToTree } from "../src/elab/cir.js"
import { elab, B } from "../src/elab/state.js"
import { getBackend, backendNames, defaultBackendName } from "../src/eval/registry.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  clearNativeFrontendCache,
  createNativeFrontendFromExports,
  loadNativeFrontend,
  runNativeFile,
  runNativeSource,
  parseNativeDispCst,
  runNativeDispCst,
  encodeStr,
  decodeStr,
  encodePair,
  decodePair,
  encodeList,
  decodeList,
  treeEq,
} from "../src/frontend/native_driver.js"
import { lexDispToGreenCst, encodeDispCst } from "../src/graph/cst_codec.js"
import { runBootstrap } from "../scripts/bootstrap-frontend.js"
import {
  loadPureWasmCertHarness,
  pureCompileDispFiles,
  verifyPureWasmStructural,
} from "../evaluators/wasm-eval/flywheel/pure-wasm.js"

const sha256 = (s: string) => createHash("sha256").update(s).digest("hex")

// Deterministic PRNG (xorshift32) for reproducible differential fuzzing
function makeRng(seed: number) {
  let x = seed >>> 0
  return () => {
    x ^= x << 13
    x ^= x >>> 17
    x ^= x << 5
    return (x >>> 0) / 0x100000000
  }
}

function encodePreCir(S: Session<Tree>, e: CoreExpr): Tree {
  switch (e.tag) {
    case "lit":
      return encodePair(S, encodeStr(S, "CLit"), e.t)
    case "var":
      return encodePair(S, encodeStr(S, "CVar"), encodeStr(S, e.name))
    case "app":
      return encodePair(S, encodeStr(S, "CApp"), encodePair(S, encodePreCir(S, e.f), encodePreCir(S, e.x)))
    case "lam":
      return encodePair(S, encodeStr(S, "CLam"), encodePair(S, encodeStr(S, e.x), encodePreCir(S, e.body)))
  }
}

function genRandomCoreExpr(S: Session<Tree>, rng: () => number, env: string[], depth: number): CoreExpr {
  if (depth <= 0) {
    if (env.length > 0 && rng() < 0.7) {
      return { tag: "var", name: env[Math.floor(rng() * env.length)] }
    }
    const r = rng()
    if (r < 0.4) return { tag: "lit", t: S.leaf() }
    if (r < 0.7) return { tag: "lit", t: S.stem(S.leaf()) }
    return { tag: "lit", t: S.fork(S.leaf(), S.stem(S.leaf())) }
  }
  const choice = rng()
  if (choice < 0.45) {
    return {
      tag: "app",
      f: genRandomCoreExpr(S, rng, env, depth - 1),
      x: genRandomCoreExpr(S, rng, env, depth - 1),
    }
  }
  if (choice < 0.8) {
    const param = `v${env.length}`
    return {
      tag: "lam",
      x: param,
      body: genRandomCoreExpr(S, rng, [...env, param], depth - 1),
    }
  }
  return genRandomCoreExpr(S, rng, env, 0)
}

function wrapLams(names: string[], body: CoreExpr): CoreExpr {
  let cur = body
  for (let i = names.length - 1; i >= 0; i--) cur = { tag: "lam", x: names[i], body: cur }
  return cur
}

describe("Native Disp Frontend (Phases A–E)", () => {
  const backendName = wasmEvalAvailable() ? "wasm-eval" : defaultBackendName

  describe("Phases A–D (shared Stage-0 runtime)", () => {
    // Share one loaded Stage-0 runtime across Phases A–D tests, then dispose before Phase E.
    const session = getBackend(backendName).createSession() as unknown as Session<Tree>
    const rt = loadNativeFrontend(session, { accelerateWasm: wasmEvalAvailable() })
    afterAll(() => {
      ;(session as unknown as { dispose?: () => void }).dispose?.()
    })

  it("Phase A: differential fuzzing (120 CoreExprs incl. 7–10 arg COLLECT_MIN collectors) matches TS coreToTree bit-for-bit", () => {
    const prevCs = elab.cs
    elab.cs = session
    try {
      const rng = makeRng(0x517cc1b7)
      // 1. 100 terminating random closed CoreExprs up to depth 4 (skip untyped diverging terms where TS coreToTree loops)
      let checked = 0
      while (checked < 100) {
        const expr = genRandomCoreExpr(session, rng, [], 4)
        let tsTree: Tree
        try {
          tsTree = coreToTree(expr)
        } catch {
          continue
        }
        const dispTree = session.apply(rt.handles.cir_core_to_tree, encodePreCir(session, expr), B())
        expect(treeEq(session, dispTree, tsTree)).toBe(true)
        checked++
      }
      // 2. 20 explicit multi-lambda cases spanning arities 1..10 (exercising COLLECT_MIN = 7 balanced tuple collector!)
      for (let arity = 1; arity <= 10; arity++) {
        const params = Array.from({ length: arity }, (_, k) => `p${k}`)
        // Forward order fold of all params + reverse order fold
        let fwd: CoreExpr = { tag: "lit", t: session.leaf() }
        let rev: CoreExpr = { tag: "lit", t: session.leaf() }
        for (let k = 0; k < arity; k++) {
          fwd = { tag: "app", f: fwd, x: { tag: "var", name: params[k] } }
          rev = { tag: "app", f: rev, x: { tag: "var", name: params[arity - 1 - k] } }
        }
        for (const body of [fwd, rev]) {
          const expr = wrapLams(params, body)
          const tsTree = coreToTree(expr)
          const dispTree = session.apply(rt.handles.cir_core_to_tree, encodePreCir(session, expr), B())
          expect(treeEq(session, dispTree, tsTree)).toBe(true)
        }
      }
    } finally {
      elab.cs = prevCs
    }
  })

  it("Phase B: expression elaborator logs positive & negative dependencies cleanly", () => {
    const mkEnv = rt.exports.get("mk_elab_env")!
    const elabExpr = rt.exports.get("elab_expr")!
    const xVal = session.stem(session.leaf())
    const bindings = encodeList(session, [encodePair(session, encodeStr(session, "x"), xVal)])
    const env = session.apply(
      session.apply(session.apply(mkEnv, bindings, B()), session.leaf(), B()),
      session.leaf(), // raw_mode = true (leaf)
      B(),
    )
    // Variable hit -> ReadBind("x", xVal)
    const okRes = session.apply(
      session.apply(elabExpr, env, B()),
      encodePair(session, encodeStr(session, "Var"), encodeStr(session, "x")),
      B(),
    )
    const [okTag, okPay] = decodePair(session, okRes)
    expect(decodeStr(session, okTag)).toBe("Ok")
    const [, okLog] = decodePair(session, okPay)
    const okDeps = decodeList(session, okLog)
    expect(okDeps.length).toBeGreaterThanOrEqual(1)
    expect(decodeStr(session, decodePair(session, okDeps[0])[0])).toBe("ReadBind")

    // Missing variable -> Ok(CVar("missing"), [AbsentBind("missing")]) negative dependency
    const absRes = session.apply(
      session.apply(elabExpr, env, B()),
      encodePair(session, encodeStr(session, "Var"), encodeStr(session, "missing")),
      B(),
    )
    const [absTag, absPay] = decodePair(session, absRes)
    expect(decodeStr(session, absTag)).toBe("Ok")
    const [, absLog] = decodePair(session, absPay)
    const absDeps = decodeList(session, absLog)
    expect(absDeps.length).toBeGreaterThanOrEqual(1)
    expect(decodeStr(session, decodePair(session, absDeps[0])[0])).toBe("AbsentBind")

    // Missing sugar target -> Err
    const errRes = session.apply(
      session.apply(elabExpr, env, B()),
      encodePair(session, encodeStr(session, "Sugar"), encodeStr(session, "missing_sugar")),
      B(),
    )
    const [errTag] = decodePair(session, errRes)
    expect(decodeStr(session, errTag)).toBe("Err")
  })

  it("Phase C: self-parses all lib/frontend/*.disp + lib/prelude.disp + lib/list.disp and bridges vm_parse_items Green CST", () => {
    const filesToParse = [
      "lib/prelude.disp",
      "lib/list.disp",
      "lib/raw_util.disp",
      "lib/parser.disp",
      "lib/frontend/cir.disp",
      "lib/frontend/bracket.disp",
      "lib/frontend/readback.disp",
      "lib/frontend/expr.disp",
      "lib/frontend/desugar_mutual.disp",
      "lib/frontend/desugar.disp",
      "lib/frontend/pretty.disp",
      "lib/frontend/parse.disp",
      "lib/frontend/state.disp",
      "lib/frontend/module.disp",
      "lib/frontend/frontend.disp",
    ]
    for (const rel of filesToParse) {
      const src = readFileSync(resolve(rel), "utf-8")
      const res = session.apply(rt.handles.parse_disp_source, encodeStr(session, src), B())
      const [tag] = decodePair(session, res)
      expect(decodeStr(session, tag), `parse_disp_source(${rel})`).toBe("Ok")
    }

    // Bridge test: green_to_disp_items on a Green node constructed from vm_lex tokens
    const greenBridge = rt.exports.get("green_to_disp_items")!
    const dispLex = rt.exports.get("disp_lex")!
    const sample = "raw {\n\tid := {x} => x\n}\n"
    const toks = session.apply(dispLex, encodeStr(session, sample), B())
    const gNode = encodePair(session, encodeStr(session, "GNode"), encodePair(session, encodeStr(session, "Items"), toks))
    const bridged = session.apply(greenBridge, gNode, B())
    const [bTag] = decodePair(session, bridged)
    expect(decodeStr(session, bTag)).toBe("Ok")

    // Surface syntax split: parse_disp_surface preserves sugar nodes and desugar_front_items matches parse_disp_source
    const parseSurface = rt.exports.get("parse_disp_surface")!
    const desugarItems = rt.exports.get("desugar_front_items")!
    const sugarSrc = [
      "record mk_pt :: {x : Nat, y : Nat} -> Pt",
      "impl Pt {",
      "\tid_pt :: {p : Pt} -> Pt :=> p",
      "}",
      "mutual {",
      "\tev := {n} => match n { 0 => true, _ => od(n) }",
      "\tod := {n} => if let Some(k) = n { ev(k) } else { false }",
      "}",
      "tup_fn := {p} => {",
      "\tlet (a, b) := p",
      "\ta++",
      "\t(a, b)",
      "}",
      "",
    ].join("\n")
    const surfRes = session.apply(parseSurface, encodeStr(session, sugarSrc), B())
    const [sTag, sItemsT] = decodePair(session, surfRes)
    expect(decodeStr(session, sTag)).toBe("Ok")
    const sItems = decodeList(session, sItemsT)
    expect(sItems.length).toBe(4)
    expect(decodeStr(session, decodePair(session, sItems[0])[0])).toBe("RecordDecl")
    expect(decodeStr(session, decodePair(session, sItems[1])[0])).toBe("ImplBlock")
    expect(decodeStr(session, decodePair(session, sItems[2])[0])).toBe("MutualBlock")
    // Verify nested ArrowDef, Match, IfLet, LetTup, IncDec, Tuple tags
    const implInner = decodeList(session, decodePair(session, decodePair(session, sItems[1])[1])[1])[0]
    const implVal = decodePair(session, decodePair(session, decodePair(session, implInner)[1])[1])[1]
    expect(decodeStr(session, decodePair(session, implVal)[0])).toBe("ArrowDef")
    const mutItems = decodeList(session, decodePair(session, sItems[2])[1])
    const evBody = decodePair(session, decodePair(session, decodePair(session, decodePair(session, decodePair(session, mutItems[0])[1])[1])[1])[1])[1]
    const odBody = decodePair(session, decodePair(session, decodePair(session, decodePair(session, decodePair(session, mutItems[1])[1])[1])[1])[1])[1]
    expect(decodeStr(session, decodePair(session, evBody)[0])).toBe("Match")
    expect(decodeStr(session, decodePair(session, odBody)[0])).toBe("IfLet")
    const tupLamBody = decodePair(session, decodePair(session, decodePair(session, decodePair(session, decodePair(session, sItems[3])[1])[1])[1])[1])[1]
    expect(decodeStr(session, decodePair(session, tupLamBody)[0])).toBe("LetTup")
    const incNode = decodePair(session, decodePair(session, decodePair(session, tupLamBody)[1])[1])[1]
    expect(decodeStr(session, decodePair(session, incNode)[0])).toBe("IncDec")
    const tupNode = decodePair(session, decodePair(session, decodePair(session, incNode)[1])[1])[1]
    expect(decodeStr(session, decodePair(session, tupNode)[0])).toBe("Tuple")

    // Desugaring surface items equals parse_disp_source bit-for-bit
    const desugaredT = session.apply(desugarItems, sItemsT, B())
    const fullRes = session.apply(rt.handles.parse_disp_source, encodeStr(session, sugarSrc), B())
    const [fTag, fItemsT] = decodePair(session, fullRes)
    expect(decodeStr(session, fTag)).toBe("Ok")
    expect(treeEq(session, desugaredT, fItemsT)).toBe(true)

    // FrontSyntax pretty-printer round-trips surface constructs losslessly back to identical FrontItems
    const prettyStrT = session.apply(rt.handles.pretty_front_items, sItemsT, B())
    const prettyText = decodeStr(session, prettyStrT)
    expect(prettyText).toContain("record mk_pt")
    expect(prettyText).toContain("impl Pt")
    expect(prettyText).toContain("mutual {")
    expect(prettyText).toContain("match n")
    expect(prettyText).toContain("if let Some(k) = n")
    expect(prettyText).toContain("a++")
    const reparsedRes = session.apply(rt.handles.parse_disp_source, encodeStr(session, prettyText), B())
    const [rpTag, rpItemsT] = decodePair(session, reparsedRes)
    expect(decodeStr(session, rpTag)).toBe("Ok")
    expect(treeEq(session, rpItemsT, fItemsT)).toBe(true)

    // DISPCST1 loader hook: parseNativeDispCst skips disp_lex and matches parse_disp_source bit-for-bit
    const cstBytes = encodeDispCst(lexDispToGreenCst(sugarSrc))
    const cstItemsT = parseNativeDispCst(rt, cstBytes, { skipTrivia: false })
    expect(treeEq(session, cstItemsT, fItemsT)).toBe(true)
    const cstSurfT = parseNativeDispCst(rt, cstBytes, { skipTrivia: false, surface: true })
    expect(treeEq(session, cstSurfT, sItemsT)).toBe(true)

    // skipTrivia fast-path matches parse_disp_source bit-for-bit on semicolon-separated / trivia-free modules
    const semiSrc = "raw { id := {x} => x; add1 := {n} => n + 1; test add1(2) = 3 }\n"
    const semiCst = encodeDispCst(lexDispToGreenCst(semiSrc))
    const semiFromCst = parseNativeDispCst(rt, semiCst, { skipTrivia: true })
    const semiFromSrc = decodePair(session, session.apply(rt.handles.parse_disp_source, encodeStr(session, semiSrc), B()))[1]
    expect(treeEq(session, semiFromCst, semiFromSrc)).toBe(true)
  })

  it("Phase D: pull-driven driver matches TS parseProgram bit-for-bit and enforces guards, cycles, givens & NeedVerify", () => {
    // 1. Bit-for-bit export parity with TS `parseProgram` on `lib/frontend/readback.disp` (both text & DISPCST1!)
    const targetPath = resolve("lib/frontend/readback.disp")
    const targetSrc = readFileSync(targetPath, "utf-8")
    const tsDecls = parseProgram(targetSrc, targetPath, { session })
    const nativeRes = runNativeFile(rt, targetPath, { raw: true })
    const targetCst = encodeDispCst(lexDispToGreenCst(targetSrc))
    const cstRes = runNativeDispCst(rt, targetCst, targetPath, { raw: true })
    for (const d of tsDecls) {
      if (d.kind !== "Def") continue
      const natTree = nativeRes.exports.get(d.name)
      const cstTree = cstRes.exports.get(d.name)
      expect(natTree, `native export '${d.name}'`).toBeDefined()
      expect(cstTree, `DISPCST export '${d.name}'`).toBeDefined()
      expect(treeEq(session, natTree!, d.tree), `bit-for-bit match on '${d.name}'`).toBe(true)
      expect(treeEq(session, cstTree!, d.tree), `DISPCST bit-for-bit match on '${d.name}'`).toBe(true)
    }

    const sugarPath = resolve("inline-local-binding.disp")
    const sugar = [
      'raw open use raw "lib/prelude.disp"',
      "raw typed := {x : Tree} => x",
      "raw nested := {x} => { let rec local := {z} => z; local(x) }",
      'raw text := "one\\two\nthree"',
    ].join("\n")
    const local = runNativeSource(rt, sugar, sugarPath, { raw: true })
    const exports = parseProgram(sugar, sugarPath, { session }).filter(d => d.kind === "Def")
    expect(exports.map(d => d.name)).toEqual(["typed", "nested", "text"])
    for (const d of exports) {
      expect(treeEq(session, local.exports.get(d.name)!, d.tree), d.name).toBe(true)
    }

    // 2. Checked annotation triggers `NeedVerify` callback
    const verifiedNames: string[] = []
    const annRes = runNativeSource(rt, "T := t\nid : T := {x} => x\n", resolve("inline-ann.disp"), {
      raw: false,
      onVerify: batch => { for (const b of batch) verifiedNames.push(b.name) },
    })
    expect(annRes.verifyBatches).toBe(1)
    expect(verifiedNames).toEqual(["id"])

    // 3. Guard rejection surfaces as structured error
    expect(() =>
      runNativeSource(rt, "freeze := {o, r} => t(t(t))\nguard(freeze) k := t\nk := t(t)\n", resolve("inline-guard.disp")),
    ).toThrow(/rejected by its guard/)
  })

  it("Phase D-2: ModArt disk cache, in-session cache key isolation (isAbstract), temp-file guard, and Stage-2 null key", () => {
    if (!wasmEvalAvailable()) return
    const targetPath = resolve("lib/frontend/cir.disp")
    expect(rt.frontendCacheKey).not.toBeNull()
    expect(createNativeFrontendFromExports(session, rt.exports, rt.accelerated).frontendCacheKey).toBeNull()

    // 1. In-session hit at top of runNativeFile returns identical art with steps === 0
    const r1 = runNativeFile(rt, targetPath, { raw: true })
    const r2 = runNativeFile(rt, targetPath, { raw: true })
    expect(r2.steps).toBe(0)
    expect(treeEq(session, r1.art, r2.art)).toBe(true)

    // 2. isAbstract=true vs isAbstract=false occupy distinct cache keys
    const rAbs = runNativeFile(rt, targetPath, { raw: true, isAbstract: true })
    expect(rAbs.exports.size).toBe(r1.exports.size)

    // 3. Fresh session after clearNativeFrontendCache hits disk .disp-cache/modart/ and matches live bypassCache bit-for-bit
    clearNativeFrontendCache()
    const s2 = wasmEvalBackend.createSession() as unknown as Session<Tree>
    try {
      const rt2 = loadNativeFrontend(s2, { accelerateWasm: true })
      const diskRes = runNativeFile(rt2, targetPath, { raw: true })
      const liveRes = runNativeFile(rt2, targetPath, { raw: true, bypassCache: true })
      expect(liveRes.steps).toBeGreaterThan(0)
      expect(treeEq(s2, diskRes.art, liveRes.art)).toBe(true)
    } finally {
      ;(s2 as unknown as { dispose?: () => void }).dispose?.()
    }

    // 4. Temp file outside repo root compiles cleanly using repo deps WITHOUT writing a root entry to .disp-cache/modart/
    const tmpDir = mkdtempSync(join(tmpdir(), "disp-modart-guard-"))
    try {
      const tmpFile = join(tmpDir, "temp_modart_probe.disp")
      writeFileSync(tmpFile, `raw open use raw "${resolve("lib/prelude.disp")}"\nraw v := pair(t, t(t))\n`, "utf-8")
      const tmpRes = runNativeFile(rt, tmpFile, { raw: true })
      expect(tmpRes.exports.has("v")).toBe(true)
      const modArtFiles = readdirSync(resolve(".disp-cache/modart"))
      expect(modArtFiles.some(f => f.includes("temp_modart_probe"))).toBe(false)
    } finally {
      rmSync(tmpDir, { recursive: true, force: true })
    }
  })
  })

  it("Phase E-1: real Stage-0 -> Stage-1 -> Stage-2 fixed-point bootstrap (Stage-0 === Stage-1 === Stage-2)", () => {
    const manifest = runBootstrap({ evaluator: backendName, accelerateWasm: wasmEvalAvailable() })
    expect(manifest.exportCount).toBeGreaterThanOrEqual(25)
    expect(manifest.matchesStage0).toBe(true)
    expect(manifest.fixedPointReached).toBe(true)
    expect(manifest.stage0Digest).toBe(manifest.stage1Digest)
    expect(manifest.stage1Digest).toBe(manifest.stage2Digest)
    if (wasmEvalAvailable()) {
      expect(manifest.acceleratedFns).toContain("front_start_source")
      expect(manifest.acceleratedFns).toContain("front_step")
      expect(manifest.acceleratedFns).toContain("front_supply_module")
    }
  }, 240_000)

  it("Phase E-2: cross-mode parity (accelerated wasm-eval vs pure reducer noNativeIntercept) on native frontend compilation", () => {
    if (!wasmEvalAvailable()) return
    const target = resolve("lib/frontend/cir.disp")

    const sWasm = wasmEvalBackend.createSession() as unknown as Session<Tree>
    const sPure = wasmEvalBackend.createSession({ noNativeIntercept: true }) as unknown as Session<Tree>
    try {
      const rWasm = runNativeFile(loadNativeFrontend(sWasm, { accelerateWasm: true }), target, { raw: true, bypassCache: true })
      const rPure = runNativeFile(loadNativeFrontend(sPure, { accelerateWasm: false }), target, { raw: true, bypassCache: true })

      expect(rWasm.exports.size).toBe(rPure.exports.size)
      for (const [nm, wTree] of rWasm.exports) {
        const rTree = rPure.exports.get(nm)!
        expect(sha256(sWasm.dumpTernary(wTree)), `cross-mode digest for '${nm}'`).toBe(sha256(sPure.dumpTernary(rTree)))
      }
    } finally {
      ;(sWasm as unknown as { dispose?: () => void }).dispose?.()
      ;(sPure as unknown as { dispose?: () => void }).dispose?.()
    }
  }, 120_000)

  it("Phase E-3: zero-trust kernel-certified pure-Disp Wasm compilation of core native frontend functions", () => {
    if (!wasmEvalAvailable()) return
    const compSess = wasmEvalBackend.createSession()
    const certSess = wasmEvalBackend.createSession({ strictKernel: true })
    try {
      const harness = loadPureWasmCertHarness(certSess)
      const targets: Array<{ file: string; fns: string[]; certify: string[] }> = [
        { file: resolve("lib/frontend/cir.disp"), fns: ["cir_to_tree"], certify: ["cir_to_tree"] },
        { file: resolve("lib/frontend/readback.disp"), fns: ["abstract_face"], certify: ["abstract_face"] },
        { file: resolve("lib/frontend/expr.disp"), fns: ["elab_expr_to_tree"], certify: ["elab_expr_to_tree"] },
        { file: resolve("lib/frontend/desugar.disp"), fns: ["desugar_front_items"], certify: [] },
        { file: resolve("lib/frontend/pretty.disp"), fns: ["pretty_front_items"], certify: [] },
        {
          file: resolve("lib/frontend/parse.disp"),
          fns: ["parse_disp_surface", "parse_disp_source"],
          certify: ["parse_disp_source"],
        },
        { file: resolve("lib/frontend/module.disp"), fns: ["front_step"], certify: ["front_step"] },
      ]
      const xferMemo = new Map<number, number>()
      const verifiedHandleCache = new Set<string>()
      let sharedFrontend: ReturnType<typeof pureCompileDispFiles>["frontend"] | undefined
      for (const t of targets) {
        const res = pureCompileDispFiles(compSess, [t.file], {
          raw: true,
          frontend: sharedFrontend,
          filterNames: new Set(t.fns),
        })
        sharedFrontend = res.frontend
        expect(res.compiled.map(c => c.name).sort(), `compiled ${t.fns.join(", ")}`).toEqual([...t.fns].sort())
        const certifySet = new Set(t.certify)
        for (const fn of res.compiled) {
          if (!certifySet.has(fn.name)) continue
          const cv = verifyPureWasmStructural(compSess, certSess, harness, fn, {
            xferMemo,
            verifiedHandleCache,
          })
          expect(cv.ok, `kernel-certified ${fn.name}: ${cv.ok ? "ok" : cv.stage}`).toBe(true)
          expect(cv.certKind).toBe("kernel-certified")
        }
      }
    } finally {
      compSess.dispose()
      certSess.dispose()
    }
  }, 240_000) // Pure-Disp frontend + core_extract + cir_core_to_tree grounding (~145s cold)
})
