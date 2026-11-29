// Host-side load-error pins for `lib/kernel/prelude.disp`'s `check_module` hook:
// an annotated export that the promoted evaluator-map kernel rejects fails module load
// with the exact failing definition name and kernel diagnostic.

import { describe, it, expect, beforeAll, beforeEach, afterEach, afterAll } from "vitest"
import { join } from "node:path"
import { mkdtempSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { parseProgram, collectSessionRoots } from "../src/compile.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import { loadMemoCache } from "../src/eval/memo-cache.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const LIB = join(process.cwd(), "lib")

type ScopedSession = Session<Tree> & {
  beginScope?(): void
  endScope?(keep: Tree[]): void
  clearCaches?(): void
  dispose?(): void
}

describe("kernel check_module rejections", () => {
  let session!: ScopedSession

  beforeAll(() => {
    session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
      .createSession() as unknown as ScopedSession
    loadMemoCache(session)
  })
  beforeEach(() => { session.beginScope?.() })
  afterEach(() => {
    if (session.endScope) session.endScope(collectSessionRoots(session))
    else session.clearCaches?.()
  })
  afterAll(() => { session.dispose?.() })

  // A checked module using the promoted kernel, loaded (and so auto-verified) from a root file.
  function load(body: string): () => unknown {
    const dir = mkdtempSync(join(tmpdir(), "disp-checked-"))
    const mod = join(dir, "mod.disp")
    writeFileSync(mod, `open use "${LIB}/kernel/prelude.disp"\n${body}\n`)
    return () => parseProgram(`open use "${mod}"\n`, join(dir, "root.disp"), { session })
  }
  it("a well-typed definition loads", () => {
    expect(load(`next : Nat -> Nat := {n} => succ(n)`)).not.toThrow()
  }, 120000)

  it("an ill-typed definition is a load error naming the failing entry", () => {
    expect(load(`dup : Nat -> Nat := {n} => pair(n, n)`))
      .toThrow(/failing entry: dup \(/)
  }, 120000)

  it("a program that returns its callback as a Nat is rejected", () => {
    expect(load(`peek : (Nat -> Nat) -> Nat := {g} => g`))
      .toThrow(/failing entry: peek \(/)
  }, 120000)

  it("a non-terminating loop is rejected under total Pi but accepted under PartialFn", () => {
    expect(load(`rec spin : {n : Nat} -> Nat :=> spin(n)`)).toThrow(/failing entry: spin \(/)
    expect(load(`spin : PartialFn(Nat, Nat) := fix({self, n} => self(n))`)).not.toThrow()
  }, 120000)

  it("only the failing definitions are named", () => {
    expect(load(`next : Nat -> Nat := {n} => succ(n)\ndup : Nat -> Nat := {n} => pair(n, n)`))
      .toThrow(/failing entry: dup \(/)
  }, 120000)

  it("as(T, f) abstracts verified helpers at call sites and rejects lying ascriptions", () => {
    const dbl = `rec dbl : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(succ(dbl(nat_pred(n)))) }`
    const quadAs = `quad : Nat -> Nat := {n} => as(Nat -> Nat, dbl)(as(Nat -> Nat, dbl)(n))`
    expect(load(`${dbl}\n${quadAs}`)).not.toThrow()
    const quadRaw = `quad : Nat -> Nat := {n} => dbl(dbl(n))`
    expect(load(`${dbl}\n${quadRaw}`)).toThrow(/failing entry: quad \(/)
    const badAs = `bad : Nat -> Nat := {n} => as(Nat -> Nat, {m} => pair(m, m))(n)`
    expect(load(badAs)).toThrow(/failing entry: bad \(/)
  }, 120000)

  it("inductive equations load while false or non-inductive equations are rejected", () => {
    const sum = `let rec sum := {a, b} => if (is_zero(a)) { b } else { succ(sum(nat_pred(a), b)) }`
    const pf = `rec sum_zero : {n : Nat} -> Eq(sum(n, 0), n) :=> if (is_zero(n)) { t } else { sum_zero(nat_pred(n)) }`
    expect(load(`${sum}\n${pf}`)).not.toThrow()
    const badPf = `rec sum_one : {n : Nat} -> Eq(sum(n, 1), n) :=> if (is_zero(n)) { t } else { sum_one(nat_pred(n)) }`
    expect(load(`${sum}\n${badPf}`)).toThrow(/failing entry: sum_one \(/)
    const idle = `idle : {n : Nat} -> Eq(sum(n, 0), n) := {_n} => t`
    expect(load(`${sum}\n${idle}`)).toThrow(/failing entry: idle \(/)
  }, 120000)

  it("stratified universe self-membership and affine violations are rejected at load time", () => {
    expect(load(`bad_u : Type_0 := Type_0`)).toThrow(/failing entry: bad_u \(/)
    expect(load(`good_u : Type_1 := Type_0`)).not.toThrow()
    expect(load(`bad_aff : AffineFn(Nat -> Nat, Nat -> Nat) := {g, x} => g(g(x))`))
      .toThrow(/failing entry: bad_aff \(/)
    expect(load(`good_aff : AffineFn(Nat -> Nat, Nat -> Nat) := {g, x} => g(x)`)).not.toThrow()
  }, 120000)

  it("search budgets are configurable via check_with: depth := 0 rejects case-splitting recursion", () => {
    expect(load(`check_module := check_with{ depth := 0 }
rec twice : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(succ(twice(nat_pred(n)))) }`))
      .toThrow(/failing entry: twice \(/)
  }, 120000)
})
