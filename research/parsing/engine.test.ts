import { describe, it, expect } from "vitest"
import {
  createDemoStore,
  defaultNamingSchemes,
  evalCore,
  formatVal,
  apps,
  ref,
} from "./core_store.js"
import {
  checkSyntaxConfig,
  cloneConfig,
  compareViews,
  createSyntaxPresets,
} from "./syntax_config.js"
import {
  projectDef,
  updateFromView,
  verifyRoundTrip,
} from "./engine.js"

describe("Research: Factored Syntax Space & Bidirectional Store", () => {
  it("evaluates all 8 seed definitions accurately", () => {
    const { store, samples } = createDemoStore()
    const expected: Record<string, string> = {
      inc: "42",
      double: "42",
      add: "9",
      fact: "120",
      pipeline_demo: "15",
      poly_id: "99",
      make_point: "{ x: 3, y: 4, sum: 7 }",
      map_double: "[2, 4, 6, 8]",
    }
    for (const s of samples) {
      const h = store.heads.get(s.defId)!
      const val = evalCore(apps(ref(h), ...s.args), store)
      expect(formatVal(val)).toBe(expected[s.defId])
    }
  })

  it("round-trips ALL 8 defs x 7 syntax presets x 4 naming schemes (224 exact Core IR hash matches)", () => {
    const { store } = createDemoStore()
    const presets = createSyntaxPresets()
    const schemes = defaultNamingSchemes()

    const failures: string[] = []
    let checked = 0

    for (const cfg of Object.values(presets)) {
      expect(checkSyntaxConfig(cfg).ok).toBe(true)
      for (const scheme of Object.values(schemes)) {
        for (const defId of store.order) {
          checked++
          const res = verifyRoundTrip(store, defId, cfg, scheme)
          if (!res.ok) {
            failures.push(`[${cfg.id} / ${scheme.id} / ${defId}]: ${res.error}`)
          }
        }
      }
    }

    expect(failures).toEqual([])
    expect(checked).toBe(8 * 7 * 4)
  })

  it("separates L1 semantic commits, L2 presentation edits, and L3 per-user renames across syntaxes", () => {
    const { store } = createDemoStore()
    const presets = createSyntaxPresets()
    const schemes = defaultNamingSchemes()
    const py = presets.python
    const hs = presets.haskell
    const pf = presets.postfix
    const rs = presets.rust
    const lisp = presets.lisp

    const origHash = store.heads.get("inc")!

    // 1. L2 edit in Python: change doc comment & param name `n` -> `val`
    const pyProj = projectDef(store, "inc", py, schemes.snake)
    const pyL2Edited = pyProj.text
      .replace("Increment a natural number by one", "Adds 1 to a Nat")
      .replace("(n: Nat)", "(val: Nat)")
      .replace("return n + 1", "return val + 1")

    const l2Out = updateFromView(store, "inc", pyL2Edited, py, schemes.snake)
    expect(l2Out.layer).toBe(2)
    expect(l2Out.newHash).toBe(origHash) // Core IR hash UNCHANGED!

    // Haskell and Postfix immediately see the updated doc and param name!
    const hsAfterL2 = projectDef(store, "inc", hs, schemes.camel)
    expect(hsAfterL2.text).toContain("-- Adds 1 to a Nat")
    expect(hsAfterL2.text).toContain("inc val = val + 1")
    const pfAfterL2 = projectDef(store, "inc", pf, schemes.kebab)
    expect(pfAfterL2.text).toContain("\\ Adds 1 to a Nat")
    expect(pfAfterL2.text).toContain("val:Nat")

    // 2. L3 rename in Alice's camelCase scheme: `inc` -> `bumpOne`
    const hsRenamed = hsAfterL2.text.replace(/^inc /gm, "bumpOne ")
    const l3Out = updateFromView(store, "inc", hsRenamed, hs, schemes.camel)
    expect(l3Out.layer).toBe(3)
    expect(l3Out.newHash).toBe(origHash) // Core IR hash STILL unchanged!
    expect(projectDef(store, "inc", hs, schemes.camel).defName).toBe("bumpOne")
    // Bob's snake_case scheme still sees `inc`!
    expect(projectDef(store, "inc", rs, schemes.snake).defName).toBe("inc")

    // 3. L1 semantic edit in Rust: change `val + 1` -> `val + 2`
    const rsProj = projectDef(store, "inc", rs, schemes.snake)
    const rsEdited = rsProj.text.replace("val + 1", "val + 2")
    const l1Out = updateFromView(store, "inc", rsEdited, rs, schemes.snake)
    expect(l1Out.layer).toBe(1)
    expect(l1Out.newHash).not.toBe(origHash)
    expect(store.defs.get(l1Out.newHash)!.parentHash).toBe(origHash)

    // Lisp and Postfix reflect the new semantic body!
    expect(projectDef(store, "inc", lisp, schemes.kebab).text).toContain("(+ val 2)")
    expect(projectDef(store, "inc", pf, schemes.kebab).text).toContain("val 2 +")
  })

  it("supports custom hybrid configs and catches syntax collisions", () => {
    const { store } = createDemoStore()
    const presets = createSyntaxPresets()
    const schemes = defaultNamingSchemes()

    // Hybrid 1: Haskell with paren_comma calls AND |> pipelines!
    const hybrid = cloneConfig(presets.haskell)
    hybrid.id = "haskell-hybrid"
    hybrid.pratt.callStyle = "paren_comma"
    hybrid.pratt.pipeOp = "|>"
    hybrid.pratt.autoPipeMinDepth = 2
    expect(checkSyntaxConfig(hybrid).ok).toBe(true)
    for (const defId of store.order) {
      expect(verifyRoundTrip(store, defId, hybrid, schemes.camel).ok).toBe(true)
    }

    // Hybrid 2: Clojure-like S-expr with `[ ]` brackets and `defn` / `fn`
    const clj = cloneConfig(presets.lisp)
    clj.id = "clojure-ish"
    clj.sexp.openParen = "["
    clj.sexp.closeParen = "]"
    clj.sexp.defKw = "defn"
    clj.sexp.lamKw = "fn"
    expect(checkSyntaxConfig(clj).ok).toBe(true)
    for (const defId of store.order) {
      expect(verifyRoundTrip(store, defId, clj, schemes.kebab).ok).toBe(true)
    }

    // Collision check: hyphenated identifiers + infix `-`
    const bad = cloneConfig(presets.ml)
    bad.allowHyphenIdent = true
    const check = checkSyntaxConfig(bad)
    expect(check.ok).toBe(false)
    expect(check.issues.some(i => i.code === "HYPHEN_MINUS_COLLISION")).toBe(true)

    // Lattice alignment report
    const alignSame = compareViews(presets.haskell, "camel", presets.ml, "snake")
    expect(alignSame.highestSharedLevel).toBe(4)
    const alignDiff = compareViews(presets.python, "snake", presets.postfix, "snake")
    expect(alignDiff.highestSharedLevel).toBe(3)
  })
})
