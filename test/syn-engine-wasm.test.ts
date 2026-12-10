import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { pureCompileDispFiles } from "../evaluators/wasm-eval/flywheel/pure-wasm.js"
import { emitMultiExportWasm, FallbackTreeArena, instantiateTreeWasm, type TreeConstEntry } from "../src/eval/wasm-emit.js"
import { loadTreeDag, type TreeConstPayload } from "../src/eval/wasm-ast.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"

const REPO_ROOT = resolve(".")
const VM_DISP = resolve(REPO_ROOT, "lib/syntax/vm.disp")
const SYN_WASM = resolve(REPO_ROOT, "website/static/syn_engine.wasm")
const SYN_MANIFEST = resolve(REPO_ROOT, "website/src/lib/disp/syn-wasm-manifest.json")

interface SynManifest {
  tconsts: TreeConstEntry[]
  exports: Record<string, { arity: number; ops: number }>
  extensions: { name: string; tier: number }[]
  dialects: Record<
    string,
    {
      label: string
      lineCmt: string
      blockOpen: string
      blockClose: string
      escapedOps: string[]
      table: TreeConstPayload
    }
  >
  bisyn: Record<
    string,
    {
      label: string
      lineCmt: string
      blockOpen: string
      blockClose: string
      table: TreeConstPayload
    }
  >
}

describe("Progressive Multi-Lingual BiSyn VM — Flywheel WASM Compilation", () => {
  it("compiles all 8 pure-Disp VM exports from lib/syntax/vm.disp to valid WebAssembly 1.0 matching Disp eval", () => {
    const session = (
      wasmEvalAvailable()
        ? wasmEvalBackend.createSession({ defaultBudget: 300_000_000 })
        : new FallbackTreeArena()
    ) as unknown as Session<number>

    const targets = new Set([
      "vm_compile_grammar",
      "vm_lex",
      "vm_parse_slot",
      "vm_parse_items",
      "vm_flatten_green",
      "vm_parse_ast",
      "vm_pretty",
      "vm_complete_at",
    ])
    const arities = new Map<string, number>([
      ["vm_compile_grammar", 5],
      ["vm_lex", 2],
      ["vm_parse_slot", 3],
      ["vm_parse_items", 3],
      ["vm_flatten_green", 1],
      ["vm_parse_ast", 3],
      ["vm_pretty", 3],
      ["vm_complete_at", 3],
    ])

    const { compiled, skipped } = pureCompileDispFiles(
      session,
      [VM_DISP],
      { filterNames: targets, arities, raw: true },
    )
    expect(skipped).toEqual([])
    expect(compiled.length).toBe(8)

    const emitted = emitMultiExportWasm(compiled.map(c => ({ name: c.name, module: c.wasmModule })))
    expect(WebAssembly.validate(emitted.bytes)).toBe(true)

    // Verify shipped website/static/syn_engine.wasm matches deterministic Flywheel output
    const shippedBytes = readFileSync(SYN_WASM)
    const manifest = JSON.parse(readFileSync(SYN_MANIFEST, "utf8")) as SynManifest
    expect(WebAssembly.validate(shippedBytes)).toBe(true)
    expect(shippedBytes.length).toBe(emitted.bytes.length)
    expect(Object.keys(manifest.exports).sort()).toEqual([
      "vm_compile_grammar",
      "vm_complete_at",
      "vm_flatten_green",
      "vm_lex",
      "vm_parse_ast",
      "vm_parse_items",
      "vm_parse_slot",
      "vm_pretty",
    ])
    expect(Object.keys(manifest.dialects).sort()).toEqual([
      "compact",
      "dense",
      "disp",
      "elixir",
      "haskell",
      "python",
      "rust",
      "scheme",
    ])
    expect(Object.keys(manifest.bisyn).sort()).toEqual([
      "compact",
      "dense",
      "disp",
      "elixir",
      "haskell",
      "python",
      "rust",
      "scheme",
    ])
    expect(manifest.extensions.length).toBeGreaterThanOrEqual(11)

    const rt = instantiateTreeWasm(shippedBytes, manifest.tconsts, session)
    const leaf = session.leaf()
    const nat = (n: number): number => {
      let h = leaf
      for (let i = 0; i < n; i++) h = session.fork(leaf, h)
      return h
    }
    const list = (xs: number[]): number => {
      let h = leaf
      for (let i = xs.length - 1; i >= 0; i--) h = session.fork(xs[i], h)
      return h
    }
    const str = (s: string): number => list([...s].map(c => nat(c.codePointAt(0)!)))
    const decodeNat = (h: number): number => {
      let n = 0
      let cur = h
      while (true) {
        const c = session.classify!(cur)
        if (c.tag !== "fork") return n
        n++
        cur = c.right
      }
    }
    const decodeList = (h: number): number[] => {
      const out: number[] = []
      let cur = h
      while (true) {
        const c = session.classify!(cur)
        if (c.tag !== "fork") return out
        out.push(c.left)
        cur = c.right
      }
    }
    const decodeStr = (h: number): string =>
      String.fromCodePoint(...decodeList(h).map(x => decodeNat(x)))

    const byName = new Map(compiled.map(c => [c.name, c.handle]))
    const applyN = (fnH: number, args: number[]): number =>
      args.reduce((acc, a) => session.apply(acc, a), fnH)
    const assertEq = (fn: string, args: number[]): number => {
      const wasmRes = rt.call(fn, ...args)
      const dispRes = applyN(byName.get(fn)!, args)
      expect(session.equal!(wasmRes, dispRes)).toBe(true)
      return wasmRes
    }

    const gtDisp = loadTreeDag(session, manifest.dialects.disp.table, leaf)
    const gtScm = loadTreeDag(session, manifest.dialects.scheme.table, leaf)
    const gtPy = loadTreeDag(session, manifest.dialects.python.table, leaf)

    // 1. Disp valid expression: WASM == Disp tree_eq + lossless flatten
    const sValid = "  // cmt\n  {x} => if (x) { 1 } else { 2 }  "
    const tValid = assertEq("vm_lex", [gtDisp, str(sValid)])
    const pValid = assertEq("vm_parse_slot", [gtDisp, str("expr"), tValid])
    const cValid = session.classify!(pValid) as { tag: "fork"; left: number; right: number }
    expect(decodeList(cValid.right)).toEqual([])
    expect(decodeStr(assertEq("vm_flatten_green", [cValid.left]))).toBe(sValid)

    // 2. Disp paired-delimiter recovery (`f(x + 1` -> missing `)`)
    const sMiss = "f(x + 1"
    const tMiss = assertEq("vm_lex", [gtDisp, str(sMiss)])
    const pMiss = assertEq("vm_parse_slot", [gtDisp, str("expr"), tMiss])
    const cMiss = session.classify!(pMiss) as { tag: "fork"; left: number; right: number }
    expect(decodeList(cMiss.right).length).toBe(1)
    expect(decodeStr(assertEq("vm_flatten_green", [cMiss.left]))).toBe(sMiss)

    // 3. Scheme paired-delimiter recovery (`(+ 1 2`)
    const sScm = "; scheme\n(+ 1 2"
    const tScm = assertEq("vm_lex", [gtScm, str(sScm)])
    const pScm = assertEq("vm_parse_slot", [gtScm, str("expr"), tScm])
    const cScm = session.classify!(pScm) as { tag: "fork"; left: number; right: number }
    expect(decodeList(cScm.right).length).toBe(1)
    expect(decodeStr(assertEq("vm_flatten_green", [cScm.left]))).toBe(sScm)

    // 4. Multi-item Tier-3 Disp module with sync error recovery
    const sMod = [
      "data Flag := On | Off",
      "nums := [1, 2, 3]",
      "@@oops",
      "pick := {k} => match k { On => 1 Off => 0 }",
      "test pick(On) = 1",
    ].join("\n")
    const tMod = assertEq("vm_lex", [gtDisp, str(sMod)])
    const pMod = assertEq("vm_parse_items", [gtDisp, str("item"), tMod])
    const cMod = session.classify!(pMod) as { tag: "fork"; left: number; right: number }
    // `@@` skips to sync token `oops` (`GError`), then `oops` lacks `:=` (`GMissing`) -> 2 diags, exact WASM==Disp
    expect(decodeList(cMod.right).length).toBe(2)
    expect(decodeStr(assertEq("vm_flatten_green", [cMod.left]))).toBe(sMod)

    // 5. Python Tier-3 with automatic `@disp` escape cokernel island
    const sPy = [
      "def nums = [1, 2, 3]",
      "# @disp guard(g) safe := {x} => x",
      "assert nums = [1, 2, 3]",
    ].join("\n")
    const tPy = assertEq("vm_lex", [gtPy, str(sPy)])
    const pPy = assertEq("vm_parse_items", [gtPy, str("item"), tPy])
    const cPy = session.classify!(pPy) as { tag: "fork"; left: number; right: number }
    expect(decodeList(cPy.right)).toEqual([])
    expect(decodeStr(assertEq("vm_flatten_green", [cPy.left]))).toBe(sPy)

    // 6. Reversible `BiSyn` VM (`vm_parse_ast` + `vm_pretty` + `vm_complete_at`):
    //    `FNoNewline`, `FPeekBalanced`, `FOptLit`, and 8-dialect WASM==Disp transpilation ring
    const gtBiDisp = loadTreeDag(session, manifest.bisyn.disp.table, leaf)
    const gtBiHs = loadTreeDag(session, manifest.bisyn.haskell.table, leaf)
    const gtBiRs = loadTreeDag(session, manifest.bisyn.rust.table, leaf)
    const gtBiPy = loadTreeDag(session, manifest.bisyn.python.table, leaf)
    const gtBiScm = loadTreeDag(session, manifest.bisyn.scheme.table, leaf)
    const gtBiEx = loadTreeDag(session, manifest.bisyn.elixir.table, leaf)
    const gtBiCmp = loadTreeDag(session, manifest.bisyn.compact.table, leaf)
    const gtBiDns = loadTreeDag(session, manifest.bisyn.dense.table, leaf)

    // 6a. `FNoNewline`: `f(x)` parses as App, `f\n(x)` stops at Var("f") with remaining tokens
    const pSameLine = assertEq("vm_parse_ast", [gtBiDisp, str("expr"), assertEq("vm_lex", [gtBiDisp, str("f(x)")])])
    const pSamePair = (session.classify!(pSameLine) as { tag: "fork"; left: number; right: number }).right
    const pSameRem = (session.classify!(pSamePair) as { tag: "fork"; left: number; right: number }).right
    expect(decodeList(pSameRem).length).toBe(0)

    const pCrossNl = assertEq("vm_parse_ast", [gtBiDisp, str("expr"), assertEq("vm_lex", [gtBiDisp, str("f\n(x)")])])
    const pCrossPair = (session.classify!(pCrossNl) as { tag: "fork"; left: number; right: number }).right
    const pCrossAst = (session.classify!(pCrossPair) as { tag: "fork"; left: number; right: number }).left
    const pCrossRem = (session.classify!(pCrossPair) as { tag: "fork"; left: number; right: number }).right
    expect(decodeStr((session.classify!(pCrossAst) as { tag: "fork"; left: number; right: number }).left)).toBe("Var")
    expect(decodeList(pCrossRem).length).toBe(3) // `(`, `x`, `)`

    // 6b. `FPeekBalanced`: distinguishes `{x} => x` (Lam), `{x : Nat} -> Nat` (Pi), and `{ let x := 1; x }` (Let)
    const pLam = assertEq("vm_parse_ast", [gtBiDisp, str("expr"), assertEq("vm_lex", [gtBiDisp, str("{x} => x")])])
    const pLet = assertEq("vm_parse_ast", [gtBiDisp, str("expr"), assertEq("vm_lex", [gtBiDisp, str("{ let x := 1; x }")])])
    const pPi = assertEq("vm_parse_ast", [gtBiDisp, str("type"), assertEq("vm_lex", [gtBiDisp, str("{x : Nat} -> Nat")])])
    const tagOf = (okRes: number) => {
      const okPair = (session.classify!(okRes) as { tag: "fork"; left: number; right: number }).right
      const ast = (session.classify!(okPair) as { tag: "fork"; left: number; right: number }).left
      return decodeStr((session.classify!(ast) as { tag: "fork"; left: number; right: number }).left)
    }
    expect(tagOf(pLam)).toBe("Lam")
    expect(tagOf(pLet)).toBe("Let")
    expect(tagOf(pPi)).toBe("Pi")

    // 6c. `FOptLit`: parses both `{ let x := 1; x }` and `{ let x := 1 x }` into the exact same AST
    const pLetNoSemi = assertEq("vm_parse_ast", [gtBiDisp, str("expr"), assertEq("vm_lex", [gtBiDisp, str("{ let x := 1 x }")])])
    const astOf = (okRes: number) => {
      const okPair = (session.classify!(okRes) as { tag: "fork"; left: number; right: number }).right
      return (session.classify!(okPair) as { tag: "fork"; left: number; right: number }).left
    }
    expect(session.equal!(astOf(pLet), astOf(pLetNoSemi))).toBe(true)

    // 6d. Native WASM==Disp 8-dialect round-trip & transpilation
    const biExpr = "{ x } => { let y := x + 1; if (y == 0) { 1 } else { inc (y * 2) } }"
    const baseAst = astOf(assertEq("vm_parse_ast", [gtBiDisp, str("expr"), assertEq("vm_lex", [gtBiDisp, str(biExpr)])]))
    const expectedRendered: Record<string, string> = {
      haskell: "\\ x -> let y = x + 1 in if y == 0 then 1 else inc (y * 2)",
      rust: "| x | { let y = x + 1; if y == 0 { 1 } else { inc (y * 2) } }",
      python: "lambda x : let y = x + 1 in 1 if y == 0 else inc (y * 2)",
      scheme: "(lambda (x) (let ((y (+ x 1))) (if (== y 0) 1 (inc (* y 2)))))",
      elixir: "fn x -> let y = x + 1 in if y == 0, do : 1, else : inc (y * 2) end",
      compact: "\\ x -> let y := x + 1; if y == 0 ? 1 : inc (y * 2)",
      dense: "\\ x := y + x 1 ? == y 0 1 @ inc * y 2",
      disp: biExpr,
    }
    for (const [id, gt] of [
      ["haskell", gtBiHs],
      ["rust", gtBiRs],
      ["python", gtBiPy],
      ["scheme", gtBiScm],
      ["elixir", gtBiEx],
      ["compact", gtBiCmp],
      ["dense", gtBiDns],
      ["disp", gtBiDisp],
    ] as const) {
      const pr = assertEq("vm_pretty", [gt, str("expr"), baseAst])
      const prC = session.classify!(pr) as { tag: "fork"; left: number; right: number }
      expect(decodeStr(prC.left)).toBe("Ok")
      const txt = decodeStr(prC.right)
      expect(txt).toBe(expectedRendered[id])
      const back = assertEq("vm_parse_ast", [gt, str("expr"), assertEq("vm_lex", [gt, str(txt)])])
      expect(session.equal!(astOf(back), baseAst)).toBe(true)
    }

    // 6f. Grammar-derived cursor autocomplete (`vm_complete_at`) matches Disp eval bit-for-bit
    for (const [gt, prefix, mustHave] of [
      [gtBiCmp, "if b ", "?"],
      [gtBiHs, "if b ", "then"],
      [gtBiRs, "if b { 1 } ", "else"],
      [gtBiEx, "fn x ", "->"],
      [gtBiDns, "", "?"],
    ] as const) {
      const compH = assertEq("vm_complete_at", [gt, str("expr"), assertEq("vm_lex", [gt, str(prefix)])])
      const exps = decodeList(compH).map(decodeStr)
      expect(exps).toContain(mustHave)
    }

    // 6e. Full module round-trip with `#raw` header and `@id` item markers (Disp <-> Compact <-> Dense, exact WASM==Disp)
    const modDisp = "raw { @ 0 id := { x } => x; @ 1 inc : Nat -> Nat := { n } => n + 1; test inc (2) = 3 }"
    const modAst = astOf(assertEq("vm_parse_ast", [gtBiDisp, str("module"), assertEq("vm_lex", [gtBiDisp, str(modDisp)])]))
    const modCmpH = assertEq("vm_pretty", [gtBiCmp, str("module"), modAst])
    const modCmpC = session.classify!(modCmpH) as { tag: "fork"; left: number; right: number }
    expect(decodeStr(modCmpC.left)).toBe("Ok")
    const modCmpTxt = decodeStr(modCmpC.right)
    expect(modCmpTxt).toBe("#raw @ 0 id := \\ x -> x; @ 1 inc : Nat -> Nat := \\ n -> n + 1; test inc 2 = 3")
    const modCmpAst = astOf(assertEq("vm_parse_ast", [gtBiCmp, str("module"), assertEq("vm_lex", [gtBiCmp, str(modCmpTxt)])]))
    expect(session.equal!(modCmpAst, modAst)).toBe(true)

    const modDnsH = assertEq("vm_pretty", [gtBiDns, str("module"), modCmpAst])
    const modDnsC = session.classify!(modDnsH) as { tag: "fork"; left: number; right: number }
    expect(decodeStr(modDnsC.left)).toBe("Ok")
    const modDnsTxt = decodeStr(modDnsC.right)
    expect(modDnsTxt).toBe("# @ 0 = id \\ x x @ 1 : inc -> Nat Nat \\ n + n 1 ! @ inc 2 3")
    const modDnsAst = astOf(assertEq("vm_parse_ast", [gtBiDns, str("module"), assertEq("vm_lex", [gtBiDns, str(modDnsTxt)])]))
    expect(session.equal!(modDnsAst, modAst)).toBe(true)

    const modBackH = assertEq("vm_pretty", [gtBiDisp, str("module"), modDnsAst])
    const modBackC = session.classify!(modBackH) as { tag: "fork"; left: number; right: number }
    expect(decodeStr(modBackC.left)).toBe("Ok")
    expect(decodeStr(modBackC.right)).toBe(modDisp)

    // 7. All 14 carved presets in `lib/syntax/presets.disp` + `hybrid_syn` run directly in WASM!
    const presetsFile = resolve(REPO_ROOT, "lib/syntax/presets.disp")
    const presetDecls = parseProgram(readFileSync(presetsFile, "utf8"), presetsFile, {
      session: session as unknown as Session<Tree>,
    })
    const presetDefs = new Map<string, number>()
    for (const d of presetDecls) {
      if (d.kind === "Def") presetDefs.set(d.name, d.tree as unknown as number)
    }
    const presetRing: [string, string][] = [
      ["haskell_syn", "--"],
      ["python_syn", "#"],
      ["rust_syn", "//"],
      ["scheme_syn", ";"],
      ["postfix_syn", "//"],
      ["polish_syn", "//"],
      ["clojure_syn", ";"],
      ["js_syn", "//"],
      ["elixir_syn", "#"],
      ["ruby_syn", "#"],
      ["lua_syn", "--"],
      ["swift_syn", "//"],
      ["ml_syn", "--"],
      ["disp_syn", "//"],
      ["hybrid_syn", "//"],
    ]
    const presetGts = new Map<string, number>()
    for (const [name, cmt] of presetRing) {
      const gH = presetDefs.get(name)!
      expect(gH).toBeDefined()
      presetGts.set(name, rt.call("vm_compile_grammar", gH, leaf, str(cmt), str(""), str("")))
    }
    const ringStart = "\\ x -> let y = x + 1 in if y == 0 then 1 else inc (y * 2)"
    let curCode = ringStart
    for (let i = 0; i < presetRing.length; i++) {
      const srcName = presetRing[i][0]
      const dstName = presetRing[(i + 1) % presetRing.length][0]
      const srcGt = presetGts.get(srcName)!
      const dstGt = presetGts.get(dstName)!
      const toksH = rt.call("vm_lex", srcGt, str(curCode))
      const parsedH = rt.call("vm_parse_ast", srcGt, str("expr"), toksH)
      const parsedC = session.classify!(parsedH) as { tag: "fork"; left: number; right: number }
      expect(decodeStr(parsedC.left), `parse failed for ${srcName} on: ${curCode}`).toBe("Ok")
      const astH = (session.classify!(parsedC.right) as { tag: "fork"; left: number; right: number }).left
      const prettyH = rt.call("vm_pretty", dstGt, str("expr"), astH)
      const prettyC = session.classify!(prettyH) as { tag: "fork"; left: number; right: number }
      expect(decodeStr(prettyC.left), `pretty failed for ${dstName}`).toBe("Ok")
      curCode = decodeStr(prettyC.right)
    }
    expect(curCode).toBe(ringStart)

    session.dispose()
  })
})
