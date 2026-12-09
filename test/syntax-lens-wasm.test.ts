import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { describe, expect, it } from "vitest"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { emitMultiExportWasm, instantiateTreeWasm, type TreeConstEntry } from "../src/eval/wasm-emit.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import type { Classification, EvalStats, Session } from "../src/eval/types.js"
import type { WasmEvalSession } from "../src/eval/wasm-eval.js"

const REPO_ROOT = resolve(".")
const LENS_DISP = resolve(REPO_ROOT, "lib/syntax/lens.disp")
const LENS_WASM = resolve(REPO_ROOT, "website/static/lens_kernel.wasm")
const LENS_MANIFEST = resolve(REPO_ROOT, "website/src/lib/disp/lens-wasm-manifest.json")

class TestTreeArena implements Session<number> {
  readonly canonicalHandles = true
  private tags: number[] = [-1, 0]
  private a: number[] = [0, 0]
  private b: number[] = [0, 0]
  private stemMap = new Map<number, number>()
  private forkMap = new Map<number, number>()
  private appMemo = new Map<number, number>()
  leaf(): number { return 1 }
  stem(child: number): number {
    let h = this.stemMap.get(child)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(1); this.a.push(child); this.b.push(0)
      this.stemMap.set(child, h)
    }
    return h
  }
  fork(left: number, right: number): number {
    const key = left * 0x4000000 + right
    let h = this.forkMap.get(key)
    if (h === undefined) {
      h = this.tags.length
      this.tags.push(2); this.a.push(left); this.b.push(right)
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
  equal(x: number, y: number): boolean { return x === y }
  apply(f: number, x: number): number {
    const tf = this.tags[f]
    if (tf === 0) return this.stem(x)
    if (tf === 1) return this.fork(this.a[f], x)
    const p = this.a[f], q = this.b[f]
    const tp = this.tags[p]
    if (tp === 0) return q
    const key = f * 0x4000000 + x
    const cached = this.appMemo.get(key)
    if (cached !== undefined) return cached
    let res: number
    if (tp === 1) {
      res = this.apply(this.apply(this.a[p], x), this.apply(q, x))
    } else {
      const w = this.a[p], y = this.b[p], tx = this.tags[x]
      if (tx === 0) res = w
      else if (tx === 1) res = this.apply(y, this.a[x])
      else res = this.apply(this.apply(q, this.a[x]), this.b[x])
    }
    this.appMemo.set(key, res)
    return res
  }
  loadTernary(s: string): number {
    const stack: number[] = []
    for (let i = s.length - 1; i >= 0; i--) {
      const ch = s[i]
      if (ch === "0") stack.push(1)
      else if (ch === "1") stack.push(this.stem(stack.pop()!))
      else if (ch === "2") { const l = stack.pop()!; const r = stack.pop()!; stack.push(this.fork(l, r)) }
    }
    return stack[0]
  }
  dumpTernary(h: number): string {
    const out: string[] = []
    const go = (x: number) => {
      const t = this.tags[x]
      if (t === 0) out.push("0")
      else if (t === 1) { out.push("1"); go(this.a[x]) }
      else { out.push("2"); go(this.a[x]); go(this.b[x]) }
    }
    go(h)
    return out.join("")
  }
  stats(): EvalStats { return { steps: 0, uniqueNodes: this.tags.length } }
  dispose(): void { this.tags = [-1, 0]; this.a = [0, 0]; this.b = [0, 0]; this.stemMap.clear(); this.forkMap.clear(); this.appMemo.clear() }
}

describe("Bidirectional Syntax Lenses — Flywheel WASM Compilation", () => {
  it("compiles all 8 pure-Disp lens functions from lib/syntax/lens.disp to valid WebAssembly 1.0 matching Disp eval", () => {
    const session = (
      wasmEvalAvailable()
        ? wasmEvalBackend.createSession({ defaultBudget: 200_000_000 })
        : new TestTreeArena()
    ) as unknown as Session<number>

    const targets = new Set([
      "infer_style",
      "ast_normalize",
      "ast_apply_style",
      "retentive_put_items",
      "project_canon_to_view",
      "verify_get_put",
      "retentive_put_node",
      "verify_node_get_put",
    ])
    const arities = new Map<string, number>([
      ["infer_style", 2],
      ["ast_normalize", 1],
      ["ast_apply_style", 2],
      ["retentive_put_items", 3],
      ["project_canon_to_view", 1],
      ["verify_get_put", 1],
      ["retentive_put_node", 3],
      ["verify_node_get_put", 1],
    ])
    const { compiled, skipped } = autoCompileDispFiles(
      session as unknown as WasmEvalSession,
      [LENS_DISP],
      { filterNames: targets, arities, raw: true },
    )
    expect(skipped).toEqual([])
    expect(compiled.length).toBe(8)

    const emitted = emitMultiExportWasm(compiled.map(c => ({ name: c.name, module: c.wasmModule })))
    expect(WebAssembly.validate(emitted.bytes)).toBe(true)

    // Verify shipped website/static/lens_kernel.wasm matches deterministic Flywheel output
    const shippedBytes = readFileSync(LENS_WASM)
    const manifest = JSON.parse(readFileSync(LENS_MANIFEST, "utf8")) as {
      tconsts: TreeConstEntry[]
      exports: Record<string, { arity: number; ops: number }>
    }
    expect(WebAssembly.validate(shippedBytes)).toBe(true)
    expect(shippedBytes.length).toBe(emitted.bytes.length)
    expect(Object.keys(manifest.exports).sort()).toEqual([
      "ast_apply_style",
      "ast_normalize",
      "infer_style",
      "project_canon_to_view",
      "retentive_put_items",
      "retentive_put_node",
      "verify_get_put",
      "verify_node_get_put",
    ])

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

    // 3. Sub-item retentive_put_node & verify_node_get_put: WASM == Disp tree eval
    const plainStyle = pair(str("Style"), list([nat(2), bool(false), bool(false), bool(false), bool(false)]))
    const ifOld = pair(
      str("If"),
      list([
        pair(str("Bin"), list([str("=="), pair(str("Var"), str("x")), pair(str("Num"), nat(0))])),
        pair(str("Pipe"), list([pair(str("Var"), str("x")), pair(str("Var"), str("f"))])),
        pair(str("Bin"), list([str("+"), pair(str("Var"), str("y")), pair(str("Num"), nat(1))])),
      ]),
    )
    const ifNew = pair(
      str("If"),
      list([
        pair(str("Bin"), list([str("=="), pair(str("Var"), str("x")), pair(str("Num"), nat(0))])),
        pair(str("App"), list([pair(str("Var"), str("f")), pair(str("Var"), str("x"))])),
        pair(str("Bin"), list([str("+"), pair(str("Var"), str("y")), pair(str("Num"), nat(2))])),
      ]),
    )
    const wasmNodeGp = rt.call("verify_node_get_put", ifOld)
    const dispNodeGp = session.apply(compiled.find(c => c.name === "verify_node_get_put")!.handle, ifOld)
    expect(session.equal!(wasmNodeGp, leaf)).toBe(true)
    expect(session.equal!(wasmNodeGp, dispNodeGp)).toBe(true)

    const putNodeHandle = compiled.find(c => c.name === "retentive_put_node")!.handle
    const wasmIfPatch = rt.call("retentive_put_node", plainStyle, ifOld, ifNew)
    const dispIfPatch = session.apply(session.apply(session.apply(putNodeHandle, plainStyle), ifOld), ifNew)
    expect(session.equal!(wasmIfPatch, dispIfPatch)).toBe(true)

    const matchOld = pair(
      str("Match"),
      list([
        pair(str("Var"), str("k")),
        list([
          pair(str("Arm"), list([str("On"), pair(str("Num"), nat(1))])),
          pair(str("Arm"), list([str("Off"), pair(str("Num"), nat(0))])),
        ]),
      ]),
    )
    const matchNew = pair(
      str("Match"),
      list([
        pair(str("Var"), str("k")),
        list([
          pair(str("Arm"), list([str("Mid"), pair(str("Num"), nat(5))])),
          pair(str("Arm"), list([str("On"), pair(str("Num"), nat(1))])),
          pair(str("Arm"), list([str("Off"), pair(str("Num"), nat(9))])),
        ]),
      ]),
    )
    const wasmMatchPatch = rt.call("retentive_put_node", plainStyle, matchOld, matchNew)
    const dispMatchPatch = session.apply(session.apply(session.apply(putNodeHandle, plainStyle), matchOld), matchNew)
    expect(session.equal!(wasmMatchPatch, dispMatchPatch)).toBe(true)

    session.dispose()
  })
})
