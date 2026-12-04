// Host-side load-error pins for `lib/kernel/prelude.disp`'s `check_module` hook:
// an annotated export that the promoted evaluator-map kernel rejects fails module load
// with the exact failing definition name and kernel diagnostic.

import { describe, it, expect, beforeAll, beforeEach, afterEach, afterAll } from "vitest"
import { join } from "node:path"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { parseProgram, collectSessionRoots } from "../src/compile.js"
import { createOptInstaller, type OptInstaller } from "../src/run.js"
import { getBackend, defaultBackendName, isCI } from "../src/eval/registry.js"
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
  let optInstaller: OptInstaller | null = null

  beforeAll(() => {
    session = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
      .createSession() as unknown as ScopedSession
    loadMemoCache(session)
    const obj = !isCI && process.env.DISP_OPT_OBJECTIVE !== "none"
      ? (process.env.DISP_OPT_OBJECTIVE ?? "x86-latency")
      : undefined
    optInstaller = createOptInstaller(session, { objective: obj, requireExisting: true })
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

  // A checked module using the promoted kernel, loaded (and so auto-verified) from a root file.
  function load(body: string): () => unknown {
    const dir = mkdtempSync(join(tmpdir(), "disp-checked-"))
    const mod = join(dir, "mod.disp")
    writeFileSync(mod, `open use "${LIB}/kernel/prelude.disp"\n${body}\n`)
    return () => parseProgram(`open use "${mod}"\n`, join(dir, "root.disp"), {
      session,
      ...(optInstaller ? { onItem: optInstaller.onParseItem } : {}),
    })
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
    expect(load(`open use raw "${LIB}/ext/resources.disp"\nbad_aff : AffineFn(Nat -> Nat, Nat -> Nat) := {g, x} => g(g(x))`))
      .toThrow(/failing entry: bad_aff \(/)
    expect(load(`open use raw "${LIB}/ext/resources.disp"\ngood_aff : AffineFn(Nat -> Nat, Nat -> Nat) := {g, x} => g(x)`)).not.toThrow()
  }, 120000)

  it("search budgets are configurable via check_with: depth := 0 rejects case-splitting recursion", () => {
    expect(load(`check_module := check_with{ depth := 0 }
rec twice : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(succ(twice(nat_pred(n)))) }`))
      .toThrow(/failing entry: twice \(/)
  }, 120000)

  it("first-class data declarations check enums, parameterized, recursive, and higher-order ADTs", () => {
    const good = `
data Color := Red | Green | Blue
data Option(A : Type) := None | Some(val : A)
data BinTree(A : Type) := Tip | Branch(left : BinTree(A), val : A, right : BinTree(A))
data Box := MkBox(fn : Nat -> Nat)

is_red : Color -> Bool := {c} => Color_elim(c, true, false, false)
unwrap_or : {o : Option(Nat), d : Nat} -> Nat :=> Option_elim(o, d, {v} => v)
rec tree_size : {tr : BinTree(Nat)} -> Nat :=>
  if let Branch l _v r = tr { succ((Nat.add : Nat -> Nat -> Nat)(tree_size(l), tree_size(r))) }
  else { 0 }
rec tree_map : {f : Nat -> Nat, tr : BinTree(Nat)} -> BinTree(Nat) :=>
  if let Branch l v r = tr { Branch(tree_map(f, l), f(v), tree_map(f, r)) }
  else { Tip }
apply_box : {b : Box, x : Nat} -> Nat :=> Box_elim(b, {fn} => fn(x))`
    expect(load(good)).not.toThrow()

    const badCtor = `
data Color := Red | Green | Blue
bad_c : Color := pair("Purple", t)`
    expect(load(badCtor)).toThrow(/failing entry: bad_c \(unknown constructor "Purple"\)/)

    const badPayload = `
data Option(A : Type) := None | Some(val : A)
bad_o : Option(Nat) := Some(false)`
    expect(load(badPayload)).toThrow(/failing entry: bad_o \(/)
  }, 120000)

  it("inline (e : T) ascription compiles to as(T, e) and diagnostics format why trees human-readably", () => {
    const dbl = `rec dbl : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(succ(dbl(nat_pred(n)))) }`
    expect(load(`${dbl}\nquad : Nat -> Nat := {n} => (dbl : Nat -> Nat)((dbl : Nat -> Nat)(n))`)).not.toThrow()
    expect(load(`bad : Nat -> Nat := {n} => ({m} => pair(m, m) : Nat -> Nat)(n)`))
      .toThrow(/failing entry: bad \(value rejected: pair\(/)
    expect(load(`bad_u : Type_0 := Type_0`))
      .toThrow(/failing entry: bad_u \(universe level too high \(got Type_1, expected <= Type_0\)\)/)
    expect(load(`bad_eq : Eq(1, 0) := t`))
      .toThrow(/failing entry: bad_eq \(not equal: 1 != 0\)/)
    expect(load(`bad_the : The(Nat, 3) := 2`))
      .toThrow(/failing entry: bad_the \(value mismatch: got 2, expected 3\)/)
  }, 120000)

  it("elab_settings type_world restricts annotations, Pi, and inline (e : T) ascriptions per world", () => {
    const inWorld = (world: string, body: string) =>
      load(`open use "${LIB}/worlds/${world}.disp"\n${body}`)

    // Total world: rejects PartialFn top-level and inline (both closed and polymorphic)
    expect(inWorld("total", `good : Nat -> Nat := {n} => succ(n)`)).not.toThrow()
    expect(inWorld("total", `bad : PartialFn(Nat, Nat) := fix({s, n} => s(n))`))
      .toThrow(/failing entry: bad \(type\) \(forbidden in type world "Total": PartialFn\)/)
    expect(inWorld("total", `bad_as : Nat -> Nat := {n} => (({m} => m) : PartialFn(Nat, Nat))(n)`))
      .toThrow(/forbidden in type world "Total": PartialFn/)
    expect(inWorld("total", `bad_open : {A : TotalType_0} -> A -> A := {A, x} => (({y} => y) : PartialFn(A, A))(x)`))
      .toThrow(/failing entry: bad_open \(forbidden in type world "Total": PartialFn\)/)

    // Pure world: rejects EffectFn
    expect(inWorld("pure", `open use raw "${LIB}/ext/resources.disp"\nbad_eff : EffectFn("IO", Unit, Unit, t, {_s, _o} => pair("Ok", t), {_s} => true, Unit) := {h} => h(t)`))
      .toThrow(/failing entry: bad_eff \(type\) \(forbidden in type world "Pure": EffectFn\)/)

    // Linear world: `A -> B` becomes LinearPi; dropping an arg or using unrestricted Fn fails
    expect(inWorld("linear", `id_lin : Nat -> Nat := {x} => x`)).not.toThrow()
    expect(inWorld("linear", `drop_lin : Nat -> Nat -> Nat := {x, y} => y`))
      .toThrow(/failing entry: drop_lin \(Linear variable unused\)/)
    expect(inWorld("linear", `bad_fn : Fn(Nat, Nat) := {x} => x`))
      .toThrow(/failing entry: bad_fn \(type\) \(forbidden in type world "Linear": unrestricted Fn/)

    // Finite world: accepts Bool/pairs, rejects Nat and functions
    expect(inWorld("finite", `ok_b : Pair(Bool, Unit) := pair(true, t)`)).not.toThrow()
    expect(inWorld("finite", `bad_n : Nat := 0`))
      .toThrow(/failing entry: bad_n \(type\) \(forbidden in type world "Fin": infinite Data type\)/)
    expect(inWorld("finite", `bad_f : Bool -> Bool := {b} => b`))
      .toThrow(/failing entry: bad_f \(type\) \(forbidden in type world "Fin": function type Pi\)/)
  }, 120000)

  it("native export Enum.new checks non-recursive and recursive ADTs, constructors, predicates, eliminator, and rejects ill-typed payloads", () => {
    const good = `
      ColorTy : Type := Enum < Red, Rgb : [Nat, Nat, Nat] >
      NatListTy : Type := Enum({Self} => < Nil, Cons : [Nat, Self] >)
      export Enum.new("Color") <
        Red
        Rgb : [Nat, Nat, Nat]
      >
      export Enum.new("NatList", {Self} => <
        Nil
        Cons : [Nat, Self]
      >)
      c1 : Color := Color.Red
      c2 : Color := Color.Rgb(1, 2, 3)
      is_red_c1 : Bool := c1.is_red
      red_channel : Color -> Nat := {c} =>
        match c {
          Color.Red => 0
          Color.Rgb(r, _g, _b) => r
        }
      l0 : NatList := NatList.Cons(1, NatList.Nil)
      rec list_len : {xs : NatList} -> Nat :=>
        match xs {
          NatList.Nil => 0
          NatList.Cons(_h, tl) => succ(list_len(tl))
        }
    `
    expect(load(good)).not.toThrow()
    const bad = `
      export Enum.new("Color") <
        Red
        Rgb : [Nat, Nat, Nat]
      >
      bad_c : Color := Color.Rgb(false, 2, 3)
    `
    expect(load(bad)).toThrow(/failing entry: bad_c \(/)
  }, 120000)

  it("lazy Record and native export Record.new check constructors, named args, defaults, getters, with_* updaters, worlds, and reject ill-typed updates", () => {
    const defs = `
      export Record.new("Inner") {
        val : Nat
        flag : Bool := true
      }
      export Record.new("Outer") {
        inner : Inner
        tag : Tree
      }
    `
    const good = `
      open use raw "${LIB}/ext/worlds.disp"
      ${defs}
      o0 : Outer := Outer.new{ tag := "hi", inner := Inner.new{ val := 7 } }
      bump : {o : Outer} -> Outer :=> o.with_inner(o.inner.with_val(succ(o.inner.val)))
      read_val : {o : Outer} -> Nat :=> o.inner.val
      anon_rec : Type := Record { a : Nat, b : Bool }
      fin_rec : FinType_0 := Record { a : Bool, b : Unit }
      tot_rec : TotalType_0 := Record([Nat, Bool])
    `
    expect(load(good)).not.toThrow()

    expect(load(`${defs}\nbad_ctor : Inner := Inner.new(false, true)`))
      .toThrow(/failing entry: bad_ctor \(/)
    expect(load(`${defs}\nbad_upd : {o : Outer} -> Outer :=> o.with_inner(o.inner.with_val(false))`))
      .toThrow(/failing entry: bad_upd \(/)
    expect(load(`open use raw "${LIB}/ext/worlds.disp"\nbad_fin : FinType_0 := Record { a : Nat, b : Bool }`))
      .toThrow(/failing entry: bad_fin \(/)
  }, 120000)

  it("unified raw <-> checked single-source Record.new reconciles inline `as` cuts in both open orders, while `use raw` stays raw", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-uni-"))
    const u = join(dir, "u.disp")
    writeFileSync(u, `
open use "${LIB}/kernel/prelude.disp"
raw {
  open use raw "${LIB}/prelude.disp"
  open use raw "${LIB}/record.disp"
  export Record.new("Box") {
    val : Nat
    flag : Bool
  }
  inc_box : {b : Box} -> Nat :=> succ((Box.val : Box -> Nat)(b))
}
`)
    expect(() => parseProgram(`open use raw "${u}"\nx := Box\n`, join(dir, "raw_only.disp"), { session }))
      .toThrow(/unresolved|unbound/i)
    expect(load(`
      open use "${u}"
      open use raw "${u}"
      b0 : Box := Box.new{ flag := true, val := 3 }
      b1 : Box := b0.with_val(inc_box(b0))
    `)).not.toThrow()
    expect(load(`
      open use raw "${u}"
      open use "${u}"
      b0 : Box := Box.new{ flag := true, val := 3 }
      b1 : Box := b0.with_val(inc_box(b0))
    `)).not.toThrow()
  }, 120000)

  it("dependent Record.new, polymorphic Record.poly, and Enum.poly / Enum.poly_rec check cleanly and reject invalid instances", () => {
    const good = `
      export Record.new("Monoid") {
        T : Type_0
        zero : T
        op : T -> T -> T
        lid : {x : T} -> Eq(op(zero, x), x)
        rid : {x : T} -> Eq(op(x, zero), x)
      }
      BoolOrMonoid : Monoid := Monoid.new{
        T := Bool
        zero := false
        op := {a, b} => a || b
        lid := {_} => t
        rid := {x} => if (x) { t } else { t }
      }
      combine3 : {m : Monoid} -> Monoid.T(m) -> Monoid.T(m) -> Monoid.T(m) -> Monoid.T(m) := {m, a, b, c} =>
        Monoid.op(m, Monoid.op(m, a, b), c)

      export Record.new("SizedList") {
        len : Nat
        items : List(Nat)
        ok : Eq(length(items), len)
        tag : Bool
      }
      sl0 : SizedList := SizedList.new{ len := 2, items := [1, 2], ok := t, tag := true }
      sl1 : SizedList := sl0.with_tag(false)

      export Record.poly("PairBox", {A, B} => { first : A, second : B })
      pb0 : PairBox(Nat, Bool) := PairBox.new{ first := 42, second := true }
      pb1 : PairBox(Bool, Bool) := pb0.with_first(false)
      pb_get : {p : PairBox(Nat, Bool)} -> Nat :=> p.first

      export Enum.poly("MyOpt", {A} => < None, Some : [A] >)
      o1 : MyOpt(Nat) := MyOpt.None
      o2 : MyOpt(Nat) := MyOpt.Some(7)
      o_check : {o : MyOpt(Nat)} -> Bool :=> o.is_some

      export Enum.poly_rec("BinTree", {A, Self} => < Leaf, Node : [A, Self, Self] >)
      tr0 : BinTree(Nat) := BinTree.Node(1, BinTree.Leaf, BinTree.Leaf)
      tr_check : {tr : BinTree(Nat)} -> Bool :=> tr.is_leaf
    `
    expect(load(good)).not.toThrow()

    expect(load(`
      export Record.new("SizedList") { len : Nat, items : List(Nat), ok : Eq(length(items), len) }
      bad_sl : SizedList := SizedList.new{ len := 3, items := [1, 2], ok := t }
    `)).toThrow(/failing entry: bad_sl \(/)

    expect(load(`
      export Record.poly("PairBox", {A, B} => { first : A, second : B })
      bad_pb : PairBox(Nat, Bool) := PairBox.new{ first := false, second := true }
    `)).toThrow(/failing entry: bad_pb \(/)

    expect(load(`
      export Enum.poly("MyOpt", {A} => < None, Some : [A] >)
      bad_opt : MyOpt(Nat) := MyOpt.Some(false)
    `)).toThrow(/failing entry: bad_opt \(/)
  }, 120000)

  it("observational Path, intensional Eq transport/J, and computational Equiv check cleanly and reject unsound promotions", () => {
    const good = `
      open use "${LIB}/eq.disp"

      open use raw "${LIB}/ext/extensions.disp"
      open use raw "${LIB}/ext/worlds.disp"
      not_not_path : Path(Bool -> Bool, {b} => not(not(b)), {b} => b) := t
      pair_path : Path(Pair(Bool -> Bool, Nat), pair({b} => not(not(b)), 3), pair({b} => b, 3)) := t
      export Record.new("FnBox") { f : Bool -> Bool, tag : Nat }
      rec_path : Path(FnBox, FnBox.new({b} => not(not(b)), 1), FnBox.new({b} => b, 1)) := t

      mod2 : Nat -> Nat := fix({go, n} => if (is_zero(n)) { 0 } else if (is_zero(nat_pred(n))) { 1 } else { go(nat_pred(nat_pred(n))) })
      Mod2 := Quotient(Nat, mod2)
      quot_eff : Path(Mod2, 0, 2) := t
      quot_elim : {x : Mod2, y : Mod2, p : Path(Mod2, x, y)} -> Eq(mod2(x), mod2(y)) :=> t

      Bit01 := Data({n} => if (is_leaf(n)) { true } else if (is_fork(n)) { if (is_leaf(n.fst)) { is_leaf(n.snd) } else { false } } else { false })
      bool_to_bit : Bool -> Bit01 := {b} => if (b) { 1 } else { 0 }
      bit_to_bool : Bit01 -> Bool := {n} => if (is_zero(n)) { false } else { true }
      bool_bit_equiv : Equiv(Bool, Bit01) := Equiv.new(
        Bool, Bit01, bool_to_bit, bit_to_bool,
        {b} => if (b) { t } else { t },
        {n} => if (is_zero(n)) { t } else { t })
      bool_bit_path : Path(Type_0, Bool, Bit01) := Equiv.to_path(Bool, Bit01, bool_bit_equiv)
      bit_flip : Bit01 -> Bit01 := {n} => if (is_zero(n)) { 1 } else { 0 }
      not_vs_bit_flip : Path(Bool -> Bool, not, Equiv.conjugate(Bool, Bit01, bool_bit_equiv, bit_flip)) := t

      fin_path : FinType_0 := Path(Bool, true, true)
      tot_path : TotalType_0 := Path(Nat -> Nat, {n} => n, {n} => n)
    `
    expect(load(good)).not.toThrow()

    expect(load(`bad_funext : Path(Nat -> Nat, {n} => n, {n} => succ(n)) := t`))
      .toThrow(/failing entry: bad_funext \(/)

    expect(load(`bad_promote : {f : Bool -> Bool, g : Bool -> Bool, p : Path(Bool -> Bool, f, g)} -> Eq(f, g) :=> t`))
      .toThrow(/failing entry: bad_promote \(/)

    expect(load(`
      open use raw "${LIB}/ext/extensions.disp"
      mod2 : Nat -> Nat := fix({go, n} => if (is_zero(n)) { 0 } else if (is_zero(nat_pred(n))) { 1 } else { go(nat_pred(nat_pred(n))) })
      Mod2 := Quotient(Nat, mod2)
      bad_quot : {x : Mod2, y : Mod2, p : Path(Mod2, x, y)} -> Eq(x, y) :=> t
    `)).toThrow(/failing entry: bad_quot \(/)

    expect(load(`
      open use "${LIB}/eq.disp"
      Bit01 := Data({n} => n == 0 || n == 1)
      bit_to_bool : Bit01 -> Bool := {n} => if (n == 0) { false } else { true }
      bad_equiv : Equiv(Bool, Bit01) := Equiv.new(Bool, Bit01, {_} => 0, bit_to_bool, {b} => if (b) { t } else { t }, {n} => if (n == 0) { t } else if (n == 1) { t } else { t })
    `)).toThrow(/failing entry: bad_equiv \(/)

    expect(load(`bad_cmp : {A : Type_0, a : A} -> Bool :=> a == a`))
      .toThrow(/failing entry: bad_cmp \(Compares abstract value\)/)
  }, 120000)

  it("stdlib Option and Result on Enum.poly check Option_elim, Result_elim, and match, and reject ill-typed payloads", () => {
    const good = `
      open use "${LIB}/std.disp"

      o_elim : {o : Option(Nat)} -> Nat :=> Option_elim(o, 0, {n} => succ(n))
      o_match : {o : Option(Nat)} -> Nat :=>
        match o {
          Option.None => 0
          Option.Some(n) => succ(n)
        }
      r_elim : {r : Result(Nat, Bool)} -> Nat :=> Result_elim(r, {n} => succ(n), {b} => if (b) { 1 } else { 0 })
      r_match : {r : Result(Nat, Bool)} -> Nat :=>
        match r {
          Result.Ok(n) => succ(n)
          Result.Err(b) => if (b) { 1 } else { 0 }
        }
      eq_ok : Eq(1, 1) := Eq.refl(Nat, 1)
    `
    expect(load(good)).not.toThrow()

    expect(load(`
      open use "${LIB}/std.disp"
      bad_opt : Option(Nat) := Option.Some(false)
    `)).toThrow(/failing entry: bad_opt \(/)

    expect(load(`
      open use "${LIB}/std.disp"
      bad_res : Result(Nat, Bool) := Result.Err(3)
    `)).toThrow(/failing entry: bad_res \(/)
  }, 120000)

  it("EffectFn supports named in/out/ret arguments with stateless defaults and alias param propagation", () => {
    const good = `
      open use "${LIB}/eq.disp"
      open use "${LIB}/either.disp"
      open use raw "${LIB}/ext/resources.disp"
      Classical : {A, R : Type} -> Type :=>
        EffectFn{ tag := "Classical", in := Unit, out := A + Not(A), ret := R }
      dne : [A] -> {nn : Not(Not(A))} -> Classical(A, A) :=> {lem} =>
        match lem(t) { Either.Left(a) => a, Either.Right(na) => nn(na) }
      EffAlias := EffectFn
      Ping : Type := EffAlias{ tag := "Ping", in := Unit, out := Bool, ret := Bool }
      do_ping : Ping := {h} => h(t)
    `
    expect(load(good)).not.toThrow()
  }, 120000)

  it("surface sugars: grouped binders, [A] Implicit, <-> / <->[T] Path, (a, b) / * / +, and comma match arms", () => {
    const good = `
      open use "${LIB}/either.disp"

      // Distributivity & round-trip Path laws using all 5 sugars together
      distribute : [A, B, C] -> {p : A * (B + C)} -> (A * B) + (A * C) :=>
        match p.snd { Either.Left(b) => Either.Left((p.fst, b)), Either.Right(c) => Either.Right((p.fst, c)) }

      undistribute : [A, B, C] -> {e : (A * B) + (A * C)} -> A * (B + C) :=>
        match e { Either.Left(ab) => (ab.fst, Either.Left(ab.snd)), Either.Right(ac) => (ac.fst, Either.Right(ac.snd)) }

      left_inv : {A, B, C : SetType_0, p : A * (B + C)} -> undistribute(distribute(p)) <-> p :=>
        match p.snd { Either.Left(_b) => t, Either.Right(_c) => t }

      right_inv : {A, B, C : SetType_0, e : (A * B) + (A * C)} -> distribute(undistribute(e)) <-> e :=>
        match e { Either.Left(_ab) => t, Either.Right(_ac) => t }

      // Explicit carrier override <->[T] and inferred Bool / function / pair paths
      fn_path : ({b} => not(not(b))) <->[Bool -> Bool] ({b} => b) := t
      bool_eq_path : {b : Bool} -> (not(not(b)) == b) <-> true :=> if (b) { t } else { t }
      pair_swap : {A, B : SetType_0, p : A * B} -> ((p.fst, p.snd) <-> p) :=> t
    `
    expect(load(good)).not.toThrow()

    expect(load(`
      bad_path : {n : Nat} -> succ(n) <-> n :=> t
    `)).toThrow(/failing entry: bad_path \(/)

    expect(load(`
      uninferrable : t <-> t := t
    `)).toThrow(/cannot infer type for '<->'/)
  }, 120000)

  it("Ring-2 plugin_api.disp mechanically hides raw engine mutation hooks", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-ring2-"))
    let idx = 0
    const loadApi = (expr: string) => () => {
      parseProgram(
        `open use raw "${LIB}/kernel/plugin_api.disp"\nx := ${expr}\n`,
        join(dir, `plugin_${idx++}.disp`),
        { session },
      )
    }
    try {
      expect(loadApi("ObsEval.seal")).not.toThrow()
      expect(loadApi("ObsEval.expose_op")).not.toThrow()
      expect(loadApi("Eval.put")).not.toThrow()
      for (const forbidden of ["Eval.on_val", "Eval.exec", "with_eq", "with_subst", "mk_prim", "on_call", "on_app"]) {
        expect(loadApi(forbidden)).toThrow(/unresolved free variable|unknown/i)
      }
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 60000)
})
