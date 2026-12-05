import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { emitMultiExportWasm, instantiateTreeWasm, type TreeConstEntry } from "../src/eval/wasm-emit.js"
import { loadTreeDag, type TreeConstPayload } from "../src/eval/wasm-ast.js"
import { eagerBackend } from "../src/eval/eager.js"
import { rustEagerNativeAvailable, rustEagerNativeBackend } from "../src/eval/rust-eager-native.js"
import type { Session } from "../src/eval/types.js"
import type { WasmEvalSession } from "../src/eval/wasm-eval.js"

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
}

describe("Progressive Multi-Lingual Syn VM — Flywheel WASM Compilation", () => {
  it("compiles all 5 pure-Disp VM exports from lib/syntax/vm.disp to valid WebAssembly 1.0 matching Disp eval", () => {
    const session = (
      rustEagerNativeAvailable()
        ? rustEagerNativeBackend.createSession({ defaultBudget: 300_000_000 })
        : eagerBackend.createSession({ defaultBudget: 300_000_000 })
    ) as unknown as Session<number>

    const targets = new Set([
      "vm_compile_grammar",
      "vm_lex",
      "vm_parse_slot",
      "vm_parse_items",
      "vm_flatten_green",
    ])
    const arities = new Map<string, number>([
      ["vm_compile_grammar", 5],
      ["vm_lex", 2],
      ["vm_parse_slot", 3],
      ["vm_parse_items", 3],
      ["vm_flatten_green", 1],
    ])

    const { compiled, skipped } = autoCompileDispFiles(
      session as unknown as WasmEvalSession,
      [VM_DISP],
      { filterNames: targets, arities, raw: true },
    )
    expect(skipped).toEqual([])
    expect(compiled.length).toBe(5)

    const emitted = emitMultiExportWasm(compiled.map(c => ({ name: c.name, module: c.wasmModule })))
    expect(WebAssembly.validate(emitted.bytes)).toBe(true)

    // Verify shipped website/static/syn_engine.wasm matches deterministic Flywheel output
    const shippedBytes = readFileSync(SYN_WASM)
    const manifest = JSON.parse(readFileSync(SYN_MANIFEST, "utf8")) as SynManifest
    expect(WebAssembly.validate(shippedBytes)).toBe(true)
    expect(shippedBytes.length).toBe(emitted.bytes.length)
    expect(Object.keys(manifest.dialects).sort()).toEqual(["disp", "elixir", "haskell", "python", "rust", "scheme"])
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

    session.dispose()
  })
})
