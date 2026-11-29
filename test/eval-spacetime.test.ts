// Differential conformance & physical-accounting tests for the `spacetime` evaluator backend
// (research/spacetime-wiring/tree-bridge.ts, registered in src/eval/registry.ts).
//
// Proves:
// 1. Exact agreement with the `eager` reference reducer on randomized terms & benchmarks.
// 2. Non-canonical handles + honest zero-memo attribution (running f(x) twice pays 2× cost).
// 3. Explicit spatial physical readouts (copies, drops, wireHops, peakNodes, energy/heat).

import { describe, it, expect } from "vitest"
import { readFileSync } from "node:fs"
import { dirname, join } from "node:path"
import { fileURLToPath } from "node:url"
import { eagerBackend } from "../src/eval/eager.js"
import { spacetimeBackend } from "../src/eval/spacetime.js"
import { getBackend, backendNames } from "../src/eval/registry.js"
import { sessionBatchRunner } from "../src/eval/batch.js"

const FIXTURE = join(dirname(fileURLToPath(import.meta.url)), "..", "bench", "programs", "lambada-benchmarks.json")
const programs: Record<string, string> = JSON.parse(readFileSync(FIXTURE, "utf8")).programs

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

describe("spacetime evaluator backend", () => {
  it("is registered in backend registry as 'spacetime'", () => {
    expect(backendNames()).toContain("spacetime")
    expect(getBackend("spacetime").name).toBe("spacetime")
  })

  it("uses non-canonical handles with structural equality and ternary round-trips", () => {
    const s = spacetimeBackend.createSession()
    expect(s.canonicalHandles).toBe(false)
    const a = s.loadTernary("2100")
    const b = s.loadTernary("2100")
    expect(a).not.toBe(b)
    expect(s.equal!(a, b)).toBe(true)
    expect(s.dumpTernary(a)).toBe("2100")
    expect(s.classify!(s.leaf())).toEqual({ tag: "leaf" })
    expect(s.classify!(s.stem(s.leaf()))).toMatchObject({ tag: "stem" })
    expect(s.classify!(s.fork(s.leaf(), s.leaf()))).toMatchObject({ tag: "fork" })
    s.dispose()
  })

  it("has zero hidden cross-run memoization (attributable cost)", () => {
    const s = spacetimeBackend.createSession()
    const fib = s.loadTernary(programs["recursive-fib"])
    const n4 = s.loadTernary(encodeNat(4))
    s.apply(fib, n4)
    const after1 = s.stats!()
    const fib2 = s.loadTernary(programs["recursive-fib"])
    const n4b = s.loadTernary(encodeNat(4))
    s.apply(fib2, n4b)
    const after2 = s.stats!()
    expect(after1.steps).toBeGreaterThan(10)
    expect(after2.steps).toBe(after1.steps * 2)
    expect(after2.copies).toBe(after1.copies * 2)
    expect(after2.drops).toBe(after1.drops * 2)
    expect(after2.wireHops).toBe(after1.wireHops * 2)
    expect(after1.heatFJ).toBeGreaterThan(0)
    s.dispose()
  })

  it("agrees with eager reference on 2000 randomized terms", () => {
    const eager = eagerBackend.createSession()
    const sp = spacetimeBackend.createSession()
    let seed = 0x51A0CE
    const rnd = (n: number): number => { seed = (seed * 1103515245 + 12345) & 0x7fffffff; return seed % n }
    const gen = (d: number): string =>
      d <= 0 || rnd(3) === 0 ? "0" : rnd(2) === 0 ? "1" + gen(d - 1) : "2" + gen(d - 1) + gen(d - 1)

    let compared = 0, agreed = 0
    for (let k = 0; k < 2000; k++) {
      const fs = gen(5), xs = gen(4)
      const run = (sess: { loadTernary(s: string): unknown; apply(f: unknown, x: unknown, b: { remaining: number }): unknown; dumpTernary(h: unknown): string }): string | null => {
        try { return sess.dumpTernary(sess.apply(sess.loadTernary(fs), sess.loadTernary(xs), { remaining: 25_000 })) }
        catch { return null }
      }
      const er = run(eager as never), sr = run(sp as never)
      if (er !== null && sr !== null) { compared++; if (er === sr) agreed++ }
    }
    expect(compared).toBeGreaterThan(200)
    expect(agreed).toBe(compared)
    expect(sp.stats!().wireHops).toBeGreaterThan(0)
    expect(sp.stats!().peakNodes).toBeGreaterThan(0)
    sp.dispose()
  })

  it("agrees with eager reference on lambada benchmarks and reports physical metrics", () => {
    const cases: Array<{ name: string; terms: string[]; expected?: string }> = [
      { name: "identity ∘ leaf", terms: ["21100", "0"], expected: "0" },
      { name: "recursive-fib(6) = 13", terms: [programs["recursive-fib"], encodeNat(6)], expected: encodeNat(13) },
      { name: "silly-exp(3) = 8", terms: [programs["silly-exp"], encodeNat(3)], expected: encodeNat(8) },
      { name: "exercise-rules(10) = true", terms: [programs["exercise-rules"], encodeNat(10)], expected: "10" },
      { name: "merge-sort([4..1]) = [1..4]", terms: [programs["merge-sort"], makeNatList(4, 1, -1)], expected: makeNatList(1, 4, 1) },
    ]
    for (const c of cases) {
      const oracle = sessionBatchRunner("eager", eagerBackend.createSession()).fold(c.terms, { remaining: 50_000_000 })
      const s = spacetimeBackend.createSession()
      const got = sessionBatchRunner("spacetime", s).fold(c.terms, { remaining: 10_000_000 })
      expect(got, `mismatch on ${c.name}`).toBe(oracle)
      if (c.expected) expect(got).toBe(c.expected)
      const st = s.stats!()
      expect(st.steps).toBeGreaterThan(0)
      expect(st.wireHops).toBeGreaterThan(0)
      s.dispose()
    }
  })
})
