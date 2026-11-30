import { describe, it, expect } from "vitest"
import { readFileSync } from "node:fs"
import { resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { apply, LEAF, stem, fork, treeEqual, type Tree } from "../src/core/tree.js"

// Pin the concrete Tree constants in `proofs/lean/SoundEval.lean` and
// `proofs/rocq/SoundEval.v` bit-for-bit against the live Disp compiler output
// (`true`, `false`, `{x} => x`, `{p} => p.snd`, `as_apply`, `as(T, f)`, `Nat`, `tree_eq`).

const src = `open use raw "prelude.disp" {}
open use raw "kernel/engine/layers.disp" {}
h_true := true
h_false := false
h_id := {x} => x
h_snd := {p} => p.snd
h_as_apply := as_apply
h_as_sample := as(t(t), t(t, t))
h_n0 := 0
h_n1 := 1
h_n2 := 2
h_n3 := 3
h_tree_eq := tree_eq
h_as := as
`

const decls = parseProgram(src, resolve("lib/_soundness_pin_host.disp"))
const compiled = (name: string): Tree => {
  const d = decls.find((x: any) => x.kind === "Def" && x.name === name) as any
  if (!d) throw new Error(`Missing compiled def ${name}`)
  return d.tree
}
const big = () => ({ remaining: 5_000_000 })

// Tiny recursive-descent parser for Tree expressions in Lean (`Tree.leaf`, `Tree.stem`, `Tree.fork`)
// and Rocq (`TLeaf`, `TStem`, `TFork`), resolving previously defined combinator names.
function parseTreeExpr(expr: string, env: Record<string, Tree>): Tree {
  const tokens = expr.match(/\(|\)|[A-Za-z_][A-Za-z0-9_.]*/g) ?? []
  let pos = 0
  const peek = () => tokens[pos]
  const eat = (tok?: string) => {
    const t = tokens[pos++]
    if (tok !== undefined && t !== tok) throw new Error(`Expected ${tok}, got ${t} in: ${expr}`)
    return t
  }
  function parseAtom(): Tree {
    const t = peek()
    if (t === "(") {
      eat("(")
      const v = parseTerm()
      eat(")")
      return v
    }
    eat()
    if (t === "Tree.leaf" || t === "TLeaf") return LEAF
    if (t in env) return env[t]
    throw new Error(`Unexpected token ${t} in: ${expr}`)
  }
  function parseTerm(): Tree {
    const t = peek()
    if (t === "Tree.stem" || t === "TStem") {
      eat()
      return stem(parseAtom())
    }
    if (t === "Tree.fork" || t === "TFork") {
      eat()
      const l = parseAtom()
      const r = parseAtom()
      return fork(l, r)
    }
    return parseAtom()
  }
  const res = parseTerm()
  if (pos !== tokens.length) throw new Error(`Trailing tokens at ${pos} in: ${expr}`)
  return res
}

function extractLeanDef(text: string, name: string): string {
  const re = new RegExp(`^def ${name}\\s*(?:\\([^)]*\\)\\s*)?:\\s*Tree\\s*:=([\\s\\S]*?)(?=\\n(?:def |theorem |inductive |structure |-- |$))`, "m")
  const m = text.match(re)
  if (!m) throw new Error(`Could not find Lean def ${name}`)
  return m[1].trim()
}

function extractRocqDef(text: string, name: string): string {
  const re = new RegExp(`^Definition ${name}\\s*(?:\\([^)]*\\)\\s*)?:\\s*Tree\\s*:=([\\s\\S]*?)\\.`, "m")
  const m = text.match(re)
  if (!m) throw new Error(`Could not find Rocq Definition ${name}`)
  return m[1].trim()
}

const leanSrc = readFileSync(resolve("proofs/lean/SoundEval.lean"), "utf8")
const rocqSrc = readFileSync(resolve("proofs/rocq/SoundEval.v"), "utf8")

function parseProofConstants(extract: (name: string) => string): Record<string, Tree> {
  const env: Record<string, Tree> = {}
  for (const name of ["tTrue", "tFalse", "combI", "combPairSnd", "asApply"]) {
    env[name] = parseTreeExpr(extract(name), env)
  }
  env.asSample = parseTreeExpr(extract("asComb"), { ...env, T: stem(LEAF), f: fork(LEAF, LEAF) })
  return env
}

const leanTrees = parseProofConstants((n) => extractLeanDef(leanSrc, n))
const rocqTrees = parseProofConstants((n) => extractRocqDef(rocqSrc, n))

const natToTree = (n: number): Tree => (n === 0 ? LEAF : fork(LEAF, natToTree(n - 1)))

describe("Lean 4 & Rocq 9 compiled-tree pinning", () => {
  it("pins true, false, id, snd, as_apply, and as(T, f) bit-for-bit across Disp, Lean 4, and Rocq 9", () => {
    const pairs: [string, Tree, Tree, Tree][] = [
      ["true / tTrue", compiled("h_true"), leanTrees.tTrue, rocqTrees.tTrue],
      ["false / tFalse", compiled("h_false"), leanTrees.tFalse, rocqTrees.tFalse],
      ["{x} => x / combI", compiled("h_id"), leanTrees.combI, rocqTrees.combI],
      ["{p} => p.snd / combPairSnd", compiled("h_snd"), leanTrees.combPairSnd, rocqTrees.combPairSnd],
      ["as_apply / asApply", compiled("h_as_apply"), leanTrees.asApply, rocqTrees.asApply],
      ["as(t(t), t(t, t)) / asComb", compiled("h_as_sample"), leanTrees.asSample, rocqTrees.asSample],
    ]
    for (const [label, dispT, leanT, rocqT] of pairs) {
      expect(treeEqual(dispT, leanT), `${label}: Disp vs Lean mismatch`).toBe(true)
      expect(treeEqual(dispT, rocqT), `${label}: Disp vs Rocq mismatch`).toBe(true)
    }
  })

  it("pins Nat encoding (natToTree) bit-for-bit against Disp literals 0..3", () => {
    for (let n = 0; n <= 3; n++) {
      expect(treeEqual(compiled(`h_n${n}`), natToTree(n))).toBe(true)
    }
  })

  it("verifies TeqSpec on Disp's compiled tree_eq", () => {
    const teq = compiled("h_tree_eq")
    const samples: Tree[] = [
      LEAF,
      stem(LEAF),
      fork(LEAF, LEAF),
      fork(stem(LEAF), fork(LEAF, stem(LEAF))),
      natToTree(2),
      natToTree(3),
    ]
    for (const a of samples) {
      const partial = apply(teq, a, big())
      for (const b of samples) {
        const res = apply(partial, b, big())
        const expected = treeEqual(a, b) ? leanTrees.tTrue : leanTrees.tFalse
        expect(treeEqual(res, expected)).toBe(true)
      }
    }
  })

  it("verifies as(T, f)(x) == f(x) on Disp's compiled as combinator", () => {
    const asFn = compiled("h_as")
    const idFn = compiled("h_id")
    const sndFn = compiled("h_snd")
    const wrappedId = apply(apply(asFn, LEAF, big()), idFn, big())
    const wrappedSnd = apply(apply(asFn, stem(LEAF), big()), sndFn, big())
    for (const x of [LEAF, stem(LEAF), fork(LEAF, stem(LEAF)), fork(stem(LEAF), LEAF)]) {
      expect(treeEqual(apply(wrappedId, x, big()), apply(idFn, x, big()))).toBe(true)
    }
    const pairSample = fork(stem(LEAF), natToTree(2))
    expect(treeEqual(apply(wrappedSnd, pairSample, big()), apply(sndFn, pairSample, big()))).toBe(true)
  })
})
