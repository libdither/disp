// Host-side kernel verification pins for PR 3:
//   1. Lawful algebraic (`Semigroup`, `Monoid`) and higher-kinded (`LawfulFunctor`, `LawfulMonad`)
//      trait records with observational `Path` laws in `lib/traits/algebra.disp`.
//   2. Indexed ADTs and GADTs via `Enum.indexed`: length-indexed `Vec(A, n)` (total `Vec.head`,
//      `Vec.tail`, `Vec.length`, `Vec.map`, `Vec.append`) and typed `Expr(T)` with total `Expr.eval`.
// Covers both positive checked loads and negative kernel rejections.

import { describe, it, expect, beforeAll, beforeEach, afterEach, afterAll } from "vitest"
import { join } from "node:path"
import { mkdtempSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { parseProgram, collectSessionRoots } from "../src/compile.js"
import { createOptInstaller, type OptInstaller } from "../src/run.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import { GraphStore, DEFAULT_GRAPH_DIR } from "../src/graph/store.js"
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

const VEC_DEFS = `
export Enum.indexed("Vec",
\t{A, n, Self} =>
\t\tif (is_zero(n)) { < VNil > }
\t\telse { < VCons : [A, Self(A, nat_pred(n))] > },
\t{Vec} => [
\t\tEnum.ctor("VNil", 0, Implicit({A} => Vec(A, 0))),
\t\tEnum.ctor("VCons", 2, Implicit({A} => Implicit({n} => A -> Vec(A, n) -> Vec(A, succ(n)))))
\t])

let rec nat_add : {a : Nat, b : Nat} -> Nat :=>
\tif (is_zero(a)) { b } else { succ(nat_add(nat_pred(a), b)) }

impl Vec {
\thead : Implicit({A} => Implicit({n} => Vec(A, succ(n)) -> A)) := {v} =>
\t\tmatch v {
\t\t\tVec.VCons(h, _tl) => h
\t\t}

\ttail : Implicit({A} => {n : Nat} -> Vec(A, succ(n)) -> Vec(A, n)) := {_n, v} =>
\t\tmatch v {
\t\t\tVec.VCons(_h, tl) => tl
\t\t}

\trec length : Implicit({A} => {n : Nat} -> Vec(A, n) -> Nat) := {n, v} =>
\t\tif (is_zero(n)) { 0 }
\t\telse {
\t\t\tmatch v {
\t\t\t\tVec.VCons(_h, tl) => succ(Vec.length(nat_pred(n), tl))
\t\t\t}
\t\t}

\trec map : Implicit({A} => Implicit({B} => {n : Nat} -> (A -> B) -> Vec(A, n) -> Vec(B, n))) := {n, f, v} =>
\t\tif (is_zero(n)) { Vec.VNil }
\t\telse {
\t\t\tmatch v {
\t\t\t\tVec.VCons(h, tl) => Vec.VCons(f(h), Vec.map(nat_pred(n), f, tl))
\t\t\t}
\t\t}

\trec append : Implicit({A} => {n : Nat, m : Nat} -> Vec(A, n) -> Vec(A, m) -> Vec(A, nat_add(n, m))) := {n, m, xs, ys} =>
\t\tif (is_zero(n)) { ys }
\t\telse {
\t\t\tmatch xs {
\t\t\t\tVec.VCons(h, tl) => Vec.VCons(h, Vec.append(nat_pred(n), m, tl, ys))
\t\t\t}
\t\t}
}
`

const EXPR_DEFS = `
export Enum.indexed("Expr",
\t{T, Self} => <
\t\tLitNat : [Nat, Eq(Nat, T)]
\t\tLitBool : [Bool, Eq(Bool, T)]
\t\tAdd : [Self(Nat), Self(Nat), Eq(Nat, T)]
\t\tIf : [Self(Bool), Self(T), Self(T)]
\t>,
\t{Expr} => [
\t\tEnum.gadt_ctor("LitNat", 1, t, Nat -> Expr(Nat)),
\t\tEnum.gadt_ctor("LitBool", 1, t, Bool -> Expr(Bool)),
\t\tEnum.gadt_ctor("Add", 2, t, Expr(Nat) -> Expr(Nat) -> Expr(Nat)),
\t\tEnum.ctor_fn(
\t\t\t"If",
\t\t\t3,
\t\t\t{_T, c, t1, t2} => pair("If", pair(c, pair(t1, t2))),
\t\t\t{T : Type_0} -> Expr(Bool) -> Expr(T) -> Expr(T) -> Expr(T))
\t])

let rec nat_add : {a : Nat, b : Nat} -> Nat :=>
\tif (is_zero(a)) { b } else { succ(nat_add(nat_pred(a), b)) }

let rec eval_bool : {e : Expr(Bool)} -> Bool :=>
\tmatch e {
\t\tExpr.LitNat(_n, _pf) => false
\t\tExpr.LitBool(b, _pf) => b
\t\tExpr.Add(_a, _b, _pf) => false
\t\tExpr.If(c, t1, t2) => if (eval_bool(c)) { eval_bool(t1) } else { eval_bool(t2) }
\t}

let rec eval_nat : {e : Expr(Nat)} -> Nat :=>
\tmatch e {
\t\tExpr.LitNat(n, _pf) => n
\t\tExpr.LitBool(_b, _pf) => 0
\t\tExpr.Add(a, b, _pf) => nat_add(eval_nat(a), eval_nat(b))
\t\tExpr.If(c, t1, t2) => if (eval_bool(c)) { eval_nat(t1) } else { eval_nat(t2) }
\t}

let eval_with := {_T, eb, en, add} =>
\tfix({go, e} =>
\t\tmatch e {
\t\t\tExpr.LitNat(n, _pf) => n
\t\t\tExpr.LitBool(b, _pf) => b
\t\t\tExpr.Add(a, b, _pf) => add(en(a), en(b))
\t\t\tExpr.If(c, t1, t2) => if (eb(c)) { go(t1) } else { go(t2) }
\t\t})

impl Expr {
\teval : {T : Type_0} -> Expr(T) -> T := {T, e} =>
\t\t(eval_with : {U : Type_0} -> (Expr(Bool) -> Bool) -> (Expr(Nat) -> Nat) -> (Nat -> Nat -> Nat) -> Expr(U) -> U)(T, eval_bool, eval_nat, nat_add, e)
}
`

describe("lawful algebraic/monad trait records and indexed ADTs / GADTs", () => {
  let session!: ScopedSession
  let optInstaller: OptInstaller | null = null
  let graphStore: GraphStore | undefined
  const verifyReplay = process.env.DISP_VERIFY_REPLAY === "1"

  beforeAll(() => {
    session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
      .createSession() as unknown as ScopedSession
    loadMemoCache(session)
    const obj = !verifyReplay && process.env.DISP_OPT_OBJECTIVE !== "none"
      ? (process.env.DISP_OPT_OBJECTIVE ?? "x86-latency")
      : undefined
    optInstaller = createOptInstaller(session, { objective: obj, requireExisting: true })
    if (!verifyReplay && process.env.DISP_GRAPH_CACHE !== "0") {
      graphStore = new GraphStore(process.env.DISP_GRAPH_DIR ?? DEFAULT_GRAPH_DIR)
    }
  })
  beforeEach(() => { session.beginScope?.() })
  afterEach(() => {
    if (session.endScope) {
      const roots = collectSessionRoots(session)
      if (optInstaller) roots.push(...optInstaller.keepHandles())
      session.endScope(roots)
    }
    else session.clearCaches?.()
  })
  afterAll(() => { session.dispose?.() })

  function load(body: string): () => unknown {
    const dir = mkdtempSync(join(tmpdir(), "disp-gadt-traits-"))
    const mod = join(dir, "mod.disp")
    writeFileSync(mod, `open use "${LIB}/surface.disp"\n${body}\n`)
    return () => parseProgram(`open use "${mod}"\n`, join(dir, "root.disp"), {
      session,
      ...(optInstaller ? { onItem: optInstaller.onParseItem } : {}),
      ...(graphStore ? { graphStore } : {}),
      verifyReplay,
    })
  }

  it("lawful Semigroup, Monoid, LawfulFunctor, and LawfulMonad module checks and runs cleanly", () => {
    expect(load(`
open use "${LIB}/option.disp"
open use "${LIB}/traits/algebra.disp"
sum3 : Nat := Semigroup.combine3(Monoid.to_semigroup(NatAddMonoid), 2, 3, 4)
sum_all : Nat := Monoid.concat_all(NatAddMonoid, [1, 2, 3])
count_trues : Nat := Monoid.fold_map(NatAddMonoid, Bool, {b} => if (b) { 1 } else { 0 }, [true, false, true])
mapped : Option(Nat) := LawfulFunctor.map(Option, OptionFunctor, Some(3), succ)
bound : Option(Nat) := LawfulMonad.flat_map(Option, OptionMonad, Some(3), {n} => Some(succ(n)))
test sum3 = 9
test sum_all = 6
test count_trues = 2
test mapped = Some(4)
test bound = Some(4)
`)).not.toThrow()
  }, 180000)

  it("unlawful Semigroup, Monoid, LawfulFunctor, and LawfulMonad instances are rejected", () => {
    // Non-associative Semigroup op: a && not(b)
    expect(load(`
open use "${LIB}/traits/algebra.disp"
bad_sg : Semigroup := Semigroup.new{
\tT := Bool
\top := {a, b} => a && not(b)
\tassoc := {a, b, c} => if (a) { if (b) { if (c) { t } else { t } } else { t } } else { t }
}
`)).toThrow(/failing entry: bad_sg \(/)

    // Non-associative Monoid op (saturating sub)
    expect(load(`
open use "${LIB}/traits/algebra.disp"
let rec sub := {a, b} => if (is_zero(b)) { a } else if (is_zero(a)) { 0 } else { sub(nat_pred(a), nat_pred(b)) }
bad_monoid_assoc : Monoid := Monoid.new{
\tT := Nat
\tzero := 0
\top := sub
\tlid := {_x} => t
\trid := {_x} => t
\tassoc := {_a, _b, _c} => t
}
`)).toThrow(/failing entry: bad_monoid_assoc \(/)

    // Wrong Monoid identity element
    expect(load(`
open use "${LIB}/traits/algebra.disp"
bad_monoid_id : Monoid := Monoid.new{
\tT := Bool
\tzero := false
\top := {a, b} => a && b
\tlid := {x} => if (x) { t } else { t }
\trid := {x} => if (x) { t } else { t }
\tassoc := {a, b, c} => if (a) { if (b) { if (c) { t } else { t } } else { t } } else { t }
}
`)).toThrow(/failing entry: bad_monoid_id \(/)

    // Unlawful Functor violating map_id
    expect(load(`
open use "${LIB}/option.disp"
open use "${LIB}/traits/algebra.disp"
bad_functor : LawfulFunctor(Option) := LawfulFunctor.new(
\tOption,
\t{_mx, _f} => None,
\t{_A, mx} => if (mx.fst == "Some") { t } else { t },
\t{_A, _B, _C, _mx, _f, _g} => t)
`)).toThrow(/failing entry: bad_functor \(/)

    // Unlawful Monad violating left_id
    expect(load(`
open use "${LIB}/option.disp"
open use "${LIB}/traits/algebra.disp"
bad_monad : LawfulMonad(Option) := pair(
\tSome,
\tpair(
\t\t{_mx, _f} => None,
\t\tpair(
\t\t\t{_A, _B, _x, _f} => t,
\t\t\tpair(
\t\t\t\t{_A, _mx} => t,
\t\t\t\t{_A, _B, _C, _mx, _f, _g} => t))))
`)).toThrow(/failing entry: bad_monad \(/)

    // Unlawful Category violating left identity (`comp(id, f) != f`)
    expect(load(`
open use "${LIB}/traits/algebra.disp"
bad_cat : Category(Unit, {_a, _b} => Bool) := pair(
\t{_a} => false,
\tpair(
\t\t{_a, _b, _c, f, g} => f && g,
\t\tpair(
\t\t\t{_a, _b, f} => if (f) { t } else { t },
\t\t\tpair(
\t\t\t\t{_a, _b, f} => if (f) { t } else { t },
\t\t\t\t{_a, _b, _c, _d, f, g, h} => if (f) { if (g) { if (h) { t } else { t } } else { t } } else { t }))))
`)).toThrow(/failing entry: bad_cat \(/)
  }, 180000)

  it("indexed Vec(A, n) checks total head/tail/length/map/append and rejects length mismatches", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-gadt-vec-"))
    const vecMod = join(dir, "vec.disp")
    writeFileSync(vecMod, `open use "${LIB}/surface.disp"\n${VEC_DEFS}\n`)
    const openVec = `open use "${vecMod}"\n`

    expect(load(`
${openVec}
v0 : Vec(Nat, 0) := Vec.VNil
v1 : Vec(Nat, 1) := Vec.VCons(10, v0)
v2 : Vec(Nat, 2) := Vec.VCons(20, v1)
h2 : Nat := Vec.head(v2)
v3 : Vec(Nat, 3) := Vec.append(2, 1, v2, v1)
test h2 = 20
test Vec.head(Vec.tail(v2)) = 10
test Vec.length(3, v3) = 3
test Vec.head(Vec.map(2, succ, v2)) = 21
`)).not.toThrow()

    // Vec.head on empty Vec(A, 0) is rejected
    expect(load(`
${openVec}
bad_head : {A : Type_0, v : Vec(A, 0)} -> A :=> Vec.head(v)
`)).toThrow(/failing entry: bad_head \(/)

    expect(load(`
${openVec}
bad_head_nat : {v : Vec(Nat, 0)} -> Nat :=> (Vec.head : Vec(Nat, 1) -> Nat)(v)
`)).toThrow(/failing entry: bad_head_nat \(/)

    // Length-index mismatches on VCons / VNil are rejected
    expect(load(`
${openVec}
bad_vcons : Vec(Nat, 0) := Vec.VCons(1, Vec.VNil)
`)).toThrow(/failing entry: bad_vcons \(/)

    expect(load(`
${openVec}
bad_vnil : Vec(Nat, 1) := Vec.VNil
`)).toThrow(/failing entry: bad_vnil \(/)
  }, 180000)

  it("typed GADT Expr(T) checks total Expr.eval and rejects ill-typed expressions", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-gadt-expr-"))
    const exprMod = join(dir, "expr.disp")
    writeFileSync(exprMod, `open use "${LIB}/surface.disp"\n${EXPR_DEFS}\n`)
    const openExpr = `open use "${exprMod}"\n`

    expect(load(`
${openExpr}
e1 : Expr(Nat) := Expr.Add(Expr.LitNat(2), Expr.LitNat(3))
e2 : Expr(Nat) := Expr.If(Nat, Expr.LitBool(false), Expr.LitNat(10), Expr.Add(Expr.LitNat(4), Expr.LitNat(5)))
e3 : Expr(Bool) := Expr.If(Bool, Expr.LitBool(true), Expr.LitBool(false), Expr.LitBool(true))
test Expr.eval(Nat, e1) = 5
test Expr.eval(Nat, e2) = 9
test Expr.eval(Bool, e3) = false
`)).not.toThrow()

    // Adding a Bool expression to a Nat expression is rejected
    expect(load(`
${openExpr}
bad_add : Expr(Nat) := Expr.Add(Expr.LitBool(true), Expr.LitNat(1))
`)).toThrow(/failing entry: bad_add \(/)

    // Non-Bool condition in Expr.If is rejected
    expect(load(`
${openExpr}
bad_if_cond : Expr(Nat) := Expr.If(Nat, Expr.LitNat(1), Expr.LitNat(2), Expr.LitNat(3))
`)).toThrow(/failing entry: bad_if_cond \(/)

    // Mismatched branch type in Expr.If is rejected
    expect(load(`
${openExpr}
bad_if_branch : Expr(Nat) := Expr.If(Nat, Expr.LitBool(true), Expr.LitNat(1), Expr.LitBool(false))
`)).toThrow(/failing entry: bad_if_branch \(/)

    // LitNat cannot inhabit Expr(Bool)
    expect(load(`
${openExpr}
bad_lit : Expr(Bool) := Expr.LitNat(5)
`)).toThrow(/failing entry: bad_lit \(/)
  }, 180000)
})
