// Differential conformance: disp's eager reducer (the oracle) vs the eager-jit N-API backend.
// Mirrors eval-rust-eager-native.test.ts (benchmarks, randomized folds, loop detection, cost
// centres), plus the JIT-specific hazards: discarded arguments must stay unevaluated, a
// compiled function must still look like its own tree to reflection, and endScope must
// never let a reused handle id run another function's compiled code.
//
// Gated on the built artifact (evaluators/eager-jit/build-native.sh); skipped otherwise, so
// the default `npm test` needs no native toolchain.

import { describe, it, expect } from "vitest"
import { readFileSync } from "node:fs"
import { fileURLToPath } from "node:url"
import { dirname, join, resolve } from "node:path"
import { eagerBackend } from "../src/eval/eager.js"
import { parseProgram } from "../src/compile.js"
import type { Session, Classification } from "../src/eval/types.js"
import { sessionBatchRunner } from "../src/eval/batch.js"
import { eagerJitBackend, eagerJitAvailable } from "../src/eval/eager-jit.js"

type JitSession = Session<number> & { jitStats?(): number[] }
const jitSession = (): JitSession => eagerJitBackend.createSession() as unknown as JitSession

const dispFold = (terms: string[], steps = 500_000_000): string =>
  sessionBatchRunner("eager", eagerBackend.createSession()).fold(terms, { remaining: steps })

const jitFold = (terms: string[], budget = 4_000_000_000): string => {
  const s = jitSession()
  try {
    return sessionBatchRunner("eager-jit", s).fold(terms, { remaining: budget })
  } finally {
    s.dispose()
  }
}

// nat → ternary, mirroring lambada benchmark/run.sh `encode_nat` (LSB-first bit list).
function encodeNat(n: number): string {
  const bits: number[] = []
  for (let m = n; m > 0; m >>= 1) bits.push(m & 1)
  let r = "0"
  for (let i = bits.length - 1; i >= 0; i--) r = (bits[i] === 1 ? "210" : "20") + r
  return r
}
function makeNatList(start: number, stop: number, step: number): string {
  let r = "0"
  for (let k = stop; k !== start - step; k -= step) r = "2" + encodeNat(k) + r
  return r
}
/// disp's unary Nat: succ(n) = t(t, n), so n is "20" n times then a leaf.
const unary = (n: number): string => "20".repeat(n) + "0"

const FIXTURE = join(dirname(fileURLToPath(import.meta.url)), "..", "bench", "programs", "lambada-benchmarks.json")
const programs: Record<string, string> = JSON.parse(readFileSync(FIXTURE, "utf8")).programs

const cases: Array<{ name: string; terms: string[]; expected?: string }> = [
  { name: "identity ∘ leaf → leaf", terms: ["21100", "0"], expected: "0" },
  { name: "value passthrough", terms: ["110"], expected: "110" },
  { name: "size(SIZE)", terms: [programs["size"], programs["size"]] },
  { name: "recursive-fib(8) = 34", terms: [programs["recursive-fib"], encodeNat(8)], expected: encodeNat(34) },
  { name: "silly-exp(4) = 16", terms: [programs["silly-exp"], encodeNat(4)], expected: encodeNat(16) },
  { name: "exercise-rules(30) = true", terms: [programs["exercise-rules"], encodeNat(30)], expected: "10" },
  { name: "merge-sort([6..1]) = [1..6]", terms: [programs["merge-sort"], makeNatList(6, 1, -1)], expected: makeNatList(1, 6, 1) },
]

// Ternary combinators: leaf "0", stem "1x", fork "2xy". K x = fork(leaf, x);
// S a b = fork(stem(a), b), so S a b z = a z (b z) (src/core/tree.ts).
const K = (x: string) => "20" + x
const S = (a: string, b: string) => "21" + a + b
const triageT = (onLeaf: string, onStem: string, onFork: string) => "22" + onLeaf + onStem + onFork
const OMEGA = "212200022000" // S I I, so omega omega → omega omega
/// A function whose every application is omega omega: S (K ω) (K ω) z = ω ω.
const DIVERGE = S(K(OMEGA), K(OMEGA))
const KLEAF = K("0")

const PRELUDE_HOST = resolve("lib/tests/_jit_host.disp")
const HOT_SRC = `open use raw "../prelude.disp" {}
rec add :: {a : Nat, b : Nat} -> Nat :=> if (is_zero(a)) { b } else { succ(add(nat_pred(a), b)) }
double := {n} => add(n, n)
flip := {v} => triage(t, {c} => t(c), {l, r} => t(r, l), v)
same := {a, b} => tree_eq(a, b)
`
type Def<H> = { kind: string; name: string; tree: H }
function compileHot<H>(s: Session<H>): (name: string) => H {
  const d = parseProgram(HOT_SRC, PRELUDE_HOST, { session: s as never }) as unknown as Def<H>[]
  return name => d.find(x => x.kind === "Def" && x.name === name)!.tree
}

/// A classification rendered as ternary, so two sessions' answers compare as strings.
function shapeOf<H>(s: Session<H>, h: H): string[] {
  const c: Classification<H> = s.classify!(h)
  if (c.tag === "leaf") return ["leaf"]
  if (c.tag === "stem") return ["stem", s.dumpTernary(c.child)]
  return ["fork", s.dumpTernary(c.left), s.dumpTernary(c.right)]
}

describe.skipIf(!eagerJitAvailable())("disp-eager ↔ eager-jit differential conformance", () => {
  for (const c of cases) {
    it(c.name, () => {
      const oracle = dispFold(c.terms)
      expect(jitFold(c.terms), `eager-jit disagrees with eager on ${c.name}`).toBe(oracle)
      if (c.expected !== undefined) expect(oracle).toBe(c.expected)
    })
  }

  it("randomized small folds agree: eager ↔ eager-jit", () => {
    let seed = 0xC0FFEE
    const rnd = () => {
      seed = (seed * 1103515245 + 12345) & 0x7fffffff
      return seed / 0x7fffffff
    }
    const genValue = (depth: number): string =>
      depth <= 0 || rnd() < 0.34 ? "0" : rnd() < 0.5 ? "1" + genValue(depth - 1) : "2" + genValue(depth - 1) + genValue(depth - 1)
    let compared = 0
    for (let i = 0; i < 50; i++) {
      const terms = [genValue(3), genValue(3)]
      let d: string, t: string
      try {
        d = dispFold(terms, 20_000_000)
      } catch {
        continue
      }
      try {
        t = jitFold(terms, 20_000_000)
      } catch {
        continue
      }
      expect(t, `disagree on fold ${JSON.stringify(terms)}`).toBe(d)
      compared++
    }
    expect(compared, "randomized differential compared no cases — guard too strict").toBeGreaterThan(15)
  })

  it("reports a definite loop quickly", () => {
    expect(() => jitFold([OMEGA, OMEGA])).toThrow(/loop detected/)
    const s = jitSession()
    try {
      const d = parseProgram(`open use raw "../prelude.disp" {}\nspin := fix({self, x} => self(x))\n`,
        resolve("lib/tests/_loop_host.disp"), { session: s as never }) as unknown as Def<number>[]
      const spin = d.find(x => x.kind === "Def" && x.name === "spin")!.tree
      const t0 = Date.now()
      expect(() => s.apply(spin, s.leaf())).toThrow(/loop detected/)
      expect(Date.now() - t0).toBeLessThan(2000)
    } finally {
      s.dispose()
    }
  })

  // S f g z = f z (g z): when f z is a K, the K drops (g z), so a diverging g z must never run.
  it("never evaluates an argument a K discards", () => {
    for (const [name, f] of [["K (K leaf)", K(KLEAF)], ["triage(K leaf, …)", triageT(KLEAF, KLEAF, K(KLEAF))]]) {
      const terms = [S(f, DIVERGE), "0"]
      expect(dispFold(terms), `eager oracle on S (${name}) diverge leaf`).toBe("0")
      const t0 = Date.now()
      expect(jitFold(terms), `eager-jit on S (${name}) diverge leaf`).toBe("0")
      expect(Date.now() - t0).toBeLessThan(2000)
    }
  })

  // Compilation is invisible to reflection: once `add` has run hot, its handle still
  // classifies, dumps, compares and triages exactly as the same tree does in TS eager. The
  // oracle loads the trees as dumped BEFORE heating (elaborating the prelude in TS eager
  // would need a multi-GB heap).
  it("reflects on a hot compiled function exactly like eager", () => {
    const s = jitSession()
    const e = eagerBackend.createSession() as unknown as Session<unknown>
    try {
      const jh = compileHot(s)
      const names = ["add", "double", "flip", "same"]
      const cold = Object.fromEntries(names.map(n => [n, s.dumpTernary(jh(n))]))
      const eh = (n: string) => e.loadTernary(cold[n])
      const add = jh("add")
      for (let i = 0; i < 2500; i++) {
        const a = i % 50
        const r = s.apply(s.apply(add, s.loadTernary(unary(a))), s.loadTernary(unary(i)))
        if (i % 250 === 0) expect(s.dumpTernary(r)).toBe(unary(a + i))
      }
      if (s.jitStats) console.log(`[eager-jit] jitStats after heating add: ${JSON.stringify(s.jitStats())}`)

      for (const n of names) {
        expect(s.dumpTernary(jh(n)), `dump(${n}) changed after heating`).toBe(cold[n])
        expect(shapeOf(s, jh(n)), `classify(${n})`).toEqual(shapeOf(e, eh(n)))
      }
      const addAgain = s.loadTernary(cold["add"])
      expect(s.equal!(add, addAgain)).toBe(true)
      expect(s.equal!(add, jh("double"))).toBe(false)
      const same = <H>(sess: Session<H>, f: H, a: H, b: H) => sess.dumpTernary(sess.apply(sess.apply(f, a), b))
      expect(same(s, jh("same"), add, addAgain)).toBe(same(e, eh("same"), eh("add"), eh("add")))
      expect(same(s, jh("same"), add, jh("double"))).toBe(same(e, eh("same"), eh("add"), eh("double")))
      expect(s.dumpTernary(s.apply(jh("flip"), add))).toBe(e.dumpTernary(e.apply(eh("flip"), eh("add"))))
      const size = <H>(sess: Session<H>, h: H) =>
        sess.dumpTernary(sess.apply(sess.loadTernary(programs["size"]), h, { remaining: 500_000_000 }), { remaining: 500_000_000 })
      expect(size(s, add)).toBe(size(e, eh("add")))
      expect(s.dumpTernary(s.apply(jh("double"), s.loadTernary(unary(21))))).toBe(unary(42))
    } finally {
      s.dispose()
      e.dispose()
    }
  })

  // endScope frees ids for reuse; code compiled for a freed handle must go with it, so a
  // different function that lands on the same id runs its own reduction.
  it("never runs stale compiled code after endScope reuses ids", () => {
    const s = jitSession()
    try {
      const add = compileHot(s)("add")
      const heat = (f: number, n: number) => {
        for (let i = 0; i < n; i++) s.apply(f, s.loadTernary(unary(i)))
      }

      // Both arguments live outside the scopes, so f1 and f2 allocate the same way and f2
      // lands on f1's freed ids.
      s.loadTernary(unary(9))
      const five = s.loadTernary(unary(5)), seven = s.loadTernary(unary(7))
      s.beginScope!()
      const f1 = s.apply(add, five)
      heat(f1, 2500)
      expect(s.dumpTernary(s.apply(f1, s.loadTernary(unary(3))))).toBe(unary(8))
      const peak = s.stats!().nodes
      s.endScope!([])
      // Freed ids are reused either as holes or by truncating the arena's dead tail.
      const after = s.stats!()
      expect(after.free > 0 || after.nodes <= f1, "endScope freed nothing; reuse is untested").toBe(true)
      expect(after.nodes).toBeLessThan(peak)

      s.beginScope!()
      const f2 = s.apply(add, seven)
      console.log(`[eager-jit] f1=${f1} f2=${f2}${f1 === f2 ? " (same id reused)" : ""}`)
      expect(f2, "f2 was not allocated in the freed id range").toBeLessThan(peak)
      for (const b of [0, 3, 100, 2499]) expect(s.dumpTernary(s.apply(f2, s.loadTernary(unary(b))))).toBe(unary(7 + b))
      heat(f2, 2500)
      expect(s.dumpTernary(s.apply(f2, s.loadTernary(unary(3))))).toBe(unary(10))
      s.endScope!([])

      expect(s.dumpTernary(s.apply(s.apply(add, s.loadTernary(unary(2))), s.loadTernary(unary(2))))).toBe(unary(4))
    } finally {
      s.dispose()
    }
  })

  it("attributes steps to definitions", () => {
    const s = jitSession()
    try {
      const names = ["(none)"]
      const d = parseProgram(`open use raw "../prelude.disp" {}
rec add :: {a : Nat, b : Nat} -> Nat :=> if (is_zero(a)) { b } else { succ(add(nat_pred(a), b)) }
double := {n} => add(n, n)
n6 := 6
n12 := 12
`, resolve("lib/tests/_profile_host.disp"), {
        session: s as never,
        onItem: it => {
          if ((it.kind !== "let" && it.kind !== "field") || !it.name || it.tree === undefined || it.name === "wait") return
          s.profileLabel!(it.tree as unknown as number, names.length, it.arity ?? 1)
          names.push(it.name)
        },
      }) as unknown as Def<number>[]
      const h = (name: string) => d.find(x => x.kind === "Def" && x.name === name)!.tree
      const at = (flat: number[], name: string) => {
        const c = names.lastIndexOf(name)
        return { incl: flat[4 * c], self: flat[4 * c + 1] }
      }
      const delta = (a: number[], b: number[], name: string) => {
        const x = at(a, name), y = at(b, name)
        return { incl: y.incl - x.incl, self: y.self - x.self }
      }
      const sumSelf = (flat: number[]) => flat.reduce((acc, v, i) => (i % 4 === 1 ? acc + v : acc), 0)
      const r0 = s.profileReport!(), t0 = s.stats!().steps
      expect(s.dumpTernary(s.apply(h("double"), h("n6")))).toBe(s.dumpTernary(h("n12")))
      const r1 = s.profileReport!(), t1 = s.stats!().steps
      expect(sumSelf(r1) - sumSelf(r0)).toBe(t1 - t0)
      expect(delta(r0, r1, "double").incl).toBe(t1 - t0)
      expect(delta(r0, r1, "add").incl).toBeGreaterThan(0)
      expect(delta(r0, r1, "add").incl).toBeLessThanOrEqual(t1 - t0)
      expect(delta(r0, r1, "add").self).toBeGreaterThan(delta(r0, r1, "double").self)
      const partial = s.apply(h("add"), h("n6"))
      const r2 = s.profileReport!(), t2 = s.stats!().steps
      s.apply(partial, h("n12"))
      const r3 = s.profileReport!(), t3 = s.stats!().steps
      expect(t3).toBeGreaterThan(t2)
      expect(delta(r2, r3, "add").incl).toBe(t3 - t2)
    } finally {
      s.dispose()
    }
  })

  it("reports non-canonical handles", () => {
    const s = jitSession()
    try {
      expect(s.canonicalHandles).toBe(false)
    } finally {
      s.dispose()
    }
  })
})
