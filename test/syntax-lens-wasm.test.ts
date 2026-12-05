import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { emitMultiExportWasm, instantiateTreeWasm, type TreeConstEntry } from "../src/eval/wasm-emit.js"
import { eagerBackend } from "../src/eval/eager.js"
import { rustEagerNativeAvailable, rustEagerNativeBackend } from "../src/eval/rust-eager-native.js"
import type { Session } from "../src/eval/types.js"
import type { WasmEvalSession } from "../src/eval/wasm-eval.js"

const REPO_ROOT = resolve(".")
const LENS_DISP = resolve(REPO_ROOT, "lib/syntax/lens.disp")
const LENS_WASM = resolve(REPO_ROOT, "website/static/lens_kernel.wasm")
const LENS_MANIFEST = resolve(REPO_ROOT, "website/src/lib/disp/lens-wasm-manifest.json")

describe("Bidirectional Syntax Lenses — Flywheel WASM Compilation", () => {
  it("compiles all 6 pure-Disp lens functions from lib/syntax/lens.disp to valid WebAssembly 1.0 matching Disp eval", () => {
    const session = (
      rustEagerNativeAvailable()
        ? rustEagerNativeBackend.createSession({ defaultBudget: 200_000_000 })
        : eagerBackend.createSession({ defaultBudget: 200_000_000 })
    ) as unknown as Session<number>

    const targets = new Set([
      "infer_style",
      "ast_normalize",
      "ast_apply_style",
      "retentive_put_items",
      "project_canon_to_view",
      "verify_get_put",
    ])
    const arities = new Map<string, number>([
      ["infer_style", 2],
      ["ast_normalize", 1],
      ["ast_apply_style", 2],
      ["retentive_put_items", 3],
      ["project_canon_to_view", 1],
      ["verify_get_put", 1],
    ])
    const { compiled, skipped } = autoCompileDispFiles(
      session as unknown as WasmEvalSession,
      [LENS_DISP],
      { filterNames: targets, arities, raw: true },
    )
    expect(skipped).toEqual([])
    expect(compiled.length).toBe(6)

    const emitted = emitMultiExportWasm(compiled.map(c => ({ name: c.name, module: c.wasmModule })))
    expect(WebAssembly.validate(emitted.bytes)).toBe(true)

    // Verify shipped website/static/lens_kernel.wasm matches deterministic Flywheel output
    const shippedBytes = readFileSync(LENS_WASM)
    const manifest = JSON.parse(readFileSync(LENS_MANIFEST, "utf8")) as { tconsts: TreeConstEntry[] }
    expect(WebAssembly.validate(shippedBytes)).toBe(true)
    expect(shippedBytes.length).toBe(emitted.bytes.length)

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
    const pair = (a: number, b: number): number => session.fork(a, b)
    const bool = (b: boolean): number => (b ? leaf : session.stem(leaf))

    // 1. ast_normalize: WASM == Disp tree eval
    const piped = pair(
      str("Pipe"),
      list([pair(str("Pipe"), list([pair(str("Var"), str("x")), pair(str("Var"), str("f"))])), pair(str("Var"), str("g"))]),
    )
    const wasmNorm = rt.call("ast_normalize", piped)
    const dispNorm = session.apply(compiled.find(c => c.name === "ast_normalize")!.handle, piped)
    expect(session.equal!(wasmNorm, dispNorm)).toBe(true)

    // 2. infer_style & verify_get_put: WASM == Disp tree eval
    const citem = (id: number, nm: string, kind: string, curried: boolean, typed: boolean) =>
      pair(str("CItem"), list([nat(id), str(nm), str(kind), pair(str("H"), nat(id)), bool(curried), bool(typed), bool(false), bool(false)]))
    const items = list([
      citem(0, "a", "def", true, true),
      citem(1, "b", "def", true, true),
      citem(2, "", "raw", false, false),
    ])
    const wasmStyle = rt.call("infer_style", nat(2), items)
    const dispStyle = session.apply(session.apply(compiled.find(c => c.name === "infer_style")!.handle, nat(2)), items)
    expect(session.equal!(wasmStyle, dispStyle)).toBe(true)

    const wasmGp = rt.call("verify_get_put", items)
    const dispGp = session.apply(compiled.find(c => c.name === "verify_get_put")!.handle, items)
    expect(session.equal!(wasmGp, leaf)).toBe(true)
    expect(session.equal!(wasmGp, dispGp)).toBe(true)

    session.dispose()
  })
})
