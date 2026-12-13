// Host-side load-error pins for `lib/surface.disp`'s `check_module` hook:
// an annotated export that the promoted evaluator-map kernel rejects fails module load
// with the exact failing definition name and kernel diagnostic.

import { describe, it, expect, beforeAll, beforeEach, afterEach, afterAll } from "vitest"
import { join } from "node:path"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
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

describe("kernel check_module rejections", () => {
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

  // A checked module using the promoted kernel, loaded (and so auto-verified) from a root file.
  function load(body: string): () => unknown {
    const dir = mkdtempSync(join(tmpdir(), "disp-checked-"))
    const mod = join(dir, "mod.disp")
    writeFileSync(mod, `open use "${LIB}/surface.disp"\n${body}\n`)
    return () => parseProgram(`open use "${mod}"\n`, join(dir, "root.disp"), {
      session,
      ...(optInstaller ? { onItem: optInstaller.onParseItem } : {}),
      ...(graphStore ? { graphStore } : {}),
      verifyReplay,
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

  it("a non-terminating loop is rejected under total Pi while fueled PartialFn checks", () => {
    expect(load(`rec spin : {n : Nat} -> Nat :=> spin(n)`)).toThrow(/failing entry: spin \(/)
    expect(load(`rec spin : PartialFn(Nat, Nat) := {fuel, n} => if (is_zero(fuel)) { pair(false, t) } else { spin(nat_pred(fuel), n) }`)).not.toThrow()
  }, 120000)

  it("only the failing definitions are named", () => {
    expect(load(`next : Nat -> Nat := {n} => succ(n)\ndup : Nat -> Nat := {n} => pair(n, n)`))
      .toThrow(/failing entry: dup \(/)
  }, 120000)

  it("as(T, f) abstracts verified helpers at call sites, uses earlier recursive definitions, and rejects lying ascriptions", () => {
    const dbl = `rec dbl : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(succ(dbl(nat_pred(n)))) }`
    const quadAuto = `quad : Nat -> Nat := {n} => dbl(dbl(n))`
    expect(load(`${dbl}\n${quadAuto}`)).not.toThrow()
    const dblRaw = `let rec dbl_raw := {n} => if (is_zero(n)) { 0 } else { succ(succ(dbl_raw(nat_pred(n)))) }`
    const quadAs = `quad : Nat -> Nat := {n} => as(Nat -> Nat, dbl_raw)(as(Nat -> Nat, dbl_raw)(n))`
    expect(load(`${dblRaw}\n${quadAs}`)).not.toThrow()
    const badAs = `bad : Nat -> Nat := {n} => as(Nat -> Nat, {m} => pair(m, m))(n)`
    expect(load(badAs)).toThrow(/failing entry: bad \(/)
  }, 120000)

  it("inductive equations load while false or non-inductive equations are rejected", () => {
    const sum = `let rec sum : Nat -> Nat -> Nat := {a, b} => if (is_zero(a)) { b } else { succ(sum(nat_pred(a), b)) }`
    const pf = `rec sum_zero : {n : Nat} -> Eq(sum(n, 0), n) :=> if (is_zero(n)) { t } else { sum_zero(nat_pred(n)) }`
    expect(load(`${sum}\n${pf}`)).not.toThrow()
    const badPf = `rec sum_one : {n : Nat} -> Eq(sum(n, 1), n) :=> if (is_zero(n)) { t } else { sum_one(nat_pred(n)) }`
    expect(load(`${sum}\n${badPf}`)).toThrow(/failing entry: sum_one \(/)
    const idle = `idle : {n : Nat} -> Eq(sum(n, 0), n) := {_n} => t`
    expect(load(`${sum}\n${idle}`)).toThrow(/failing entry: idle \(/)
  }, 120000)

  it("stratified universe self-membership is rejected at load time", () => {
    expect(load(`bad_u : Type_0 := Type_0`)).toThrow(/failing entry: bad_u \(/)
    expect(load(`good_u : Type_1 := Type_0`)).not.toThrow()
  }, 120000)

  it("search budgets are configurable via seed_depth: depth 0 rejects case-splitting recursion", () => {
    expect(load(`let elab_settings := cons(pair("seed_depth", 0), elab_settings)
rec twice : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(succ(twice(nat_pred(n)))) }`))
      .toThrow(/failing entry: twice \(/)
  }, 120000)

  it("first-class data declarations check enums, parameterized, recursive, and higher-order ADTs", () => {
    const good = `
open use "${LIB}/nat.disp"
data Color := Red | Green | Blue
data Option(A : Type) := None | Some(val : A)
data BinTree(A : Type) := Tip | Branch(left : BinTree(A), val : A, right : BinTree(A))
data Box := MkBox(fn : Nat -> Nat)

is_red : Color -> Bool := {c} => Color_elim(c, true, false, false)
unwrap_or : {o : Option(Nat), d : Nat} -> Nat :=> Option_elim(o, d, {v} => v)
rec tree_size : {tr : BinTree(Nat)} -> Nat :=>
  if let Branch l _v r = tr { succ(Nat.add(tree_size(l), tree_size(r))) }
  else { 0 }
rec tree_map : {tr : BinTree(Nat), f : Nat -> Nat} -> BinTree(Nat) :=>
  if let Branch l v r = tr { Branch(tree_map(l, f), f(v), tree_map(r, f)) }
  else { Tip }
apply_box : {b : Box, x : Nat} -> Nat :=> Box_elim(b, {fn} => fn(x))`
    expect(load(good)).not.toThrow()

    const badCtor = `
data Color := Red | Green | Blue
bad_c : Color := pair("Purple", t)`
    expect(load(badCtor)).toThrow(/failing entry: bad_c \(/)

    const badPayload = `
data Option(A : Type) := None | Some(val : A)
bad_o : Option(Nat) := Some(false)`
    expect(load(badPayload)).toThrow(/failing entry: bad_o \(/)
  }, 120000)

  it("inline (e : T) ascription compiles to as(T, e) and diagnostics explain rejections human-readably", () => {
    const dbl = `let rec dbl_raw := {n} => if (is_zero(n)) { 0 } else { succ(succ(dbl_raw(nat_pred(n)))) }`
    expect(load(`${dbl}\nquad : Nat -> Nat := {n} => (dbl_raw : Nat -> Nat)((dbl_raw : Nat -> Nat)(n))`)).not.toThrow()
    expect(load(`bad : Nat -> Nat := {n} => ({m} => pair(m, m) : Nat -> Nat)(n)`))
      .toThrow(/failing entry: bad \(/)
    expect(load(`bad_u : Type_0 := Type_0`))
      .toThrow(/failing entry: bad_u \(/)
    expect(load(`bad_eq : Eq(1, 0) := t`))
      .toThrow(/failing entry: bad_eq \(Eq mismatch:/)
    expect(load(`bad_the : The(Nat, 3) := 2`))
      .toThrow(/failing entry: bad_the \(/)
  }, 120000)

  it("native export Enum.new checks non-recursive and recursive ADTs, constructors, predicates, eliminator, and rejects ill-typed payloads", () => {
    const good = `
      ColorTy : Type := Enum < Red, Rgb : [Nat, Nat, Nat] >
      NatListTy : Type := Enum({Self} => < Nil, Cons : [Nat, Self] >)
      export Enum.new("Color") <
        Red
        Rgb : [Nat, Nat, Nat]
      >
      export Enum.new("NatList", Enum.fix({Self} => <
        Nil
        Cons : [Nat, Self]
      >))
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

  it("lazy Record and native export Record.new check constructors, named args, defaults, getters, with_* updaters, and reject ill-typed updates", () => {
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
      ${defs}
      o0 : Outer := Outer.new{ tag := "hi", inner := Inner.new{ val := 7 } }
      bump : {o : Outer} -> Outer :=> o.with_inner(o.inner.with_val(succ(o.inner.val)))
      read_val : {o : Outer} -> Nat :=> o.inner.val
      anon_rec : Type := Record { a : Nat, b : Bool }
      tot_rec : TotalType_0 := Record([Nat, Bool])
    `
    expect(load(good)).not.toThrow()

    expect(load(`${defs}\nbad_ctor : Inner := Inner.new(false, true)`))
      .toThrow(/failing entry: bad_ctor \(/)
    expect(load(`${defs}\nbad_upd : {o : Outer} -> Outer :=> o.with_inner(o.inner.with_val(false))`))
      .toThrow(/failing entry: bad_upd \(/)
  }, 120000)

  it("unified raw <-> checked single-source Record.new reconciles inline `as` cuts in both open orders, while `use raw` stays raw", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-uni-"))
    const u = join(dir, "u.disp")
    writeFileSync(u, `
open use "${LIB}/surface.disp"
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
      open use "${LIB}/list.disp"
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
        items : List(Tree)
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

      export Enum.new("UnifiedOpt", {A} => < UNone, USome : [A] >)
      uo1 : UnifiedOpt(Nat) := UnifiedOpt.USome(9)
      uo_check : {o : UnifiedOpt(Nat)} -> Bool :=> o.is_u_some

      export Enum.new("UnifiedTree", {A} => Enum.fix({Self} => < ULeaf, UNode : [A, Self, Self] >))
      ut0 : UnifiedTree(Nat) := UnifiedTree.UNode(1, UnifiedTree.ULeaf, UnifiedTree.ULeaf)
      ut_check : {tr : UnifiedTree(Nat)} -> Bool :=> tr.is_u_leaf

      export Enum.with_tags({_n, i} => succ(i), "TaggedOpt", {A} => < TNone, TSome : [A] >)
      to_tag : Eq(TaggedOpt.TSome(3), pair(2, 3)) := t
    `
    expect(load(good)).not.toThrow()

    expect(load(`
      open use "${LIB}/list.disp"
      export Record.new("SizedList") { len : Nat, items : List(Tree), ok : Eq(length(items), len) }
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

    expect(load(`
      export Enum.new("UnifiedTree", {A} => Enum.fix({Self} => < ULeaf, UNode : [A, Self, Self] >))
      bad_ut : UnifiedTree(Nat) := UnifiedTree.UNode(false, UnifiedTree.ULeaf, UnifiedTree.ULeaf)
    `)).toThrow(/failing entry: bad_ut \(/)
  }, 120000)

  it("observational Path, intensional Eq transport/J, and computational Equiv check cleanly and reject unsound promotions", () => {
    const good = `
      open use "${LIB}/eq.disp"

      not_not_path : Path(Bool -> Bool, {b} => not(not(b)), {b} => b) := {b} => if (b) { t } else { t }
      pair_path : Path(Pair(Bool -> Bool, Nat), pair({b} => not(not(b)), 3), pair({b} => b, 3)) := pair({b} => if (b) { t } else { t }, t)
      export Record.new("FnBox") { f : Bool -> Bool, tag : Nat }
      rec_path : Path(FnBox, FnBox.new({b} => not(not(b)), 1), FnBox.new({b} => b, 1)) := pair({b} => if (b) { t } else { t }, t)

      Bit01 := Data({n} => if (is_leaf(n)) { true } else if (is_fork(n)) { if (is_leaf(n.fst)) { is_leaf(n.snd) } else { false } } else { false })
      bool_to_bit : Bool -> Bit01 := {b} => if (b) { 1 } else { 0 }
      bit_to_bool : Bit01 -> Bool := {n} => if (is_zero(n)) { false } else { true }
      bool_bit_equiv : Equiv(Bool, Bit01) := Equiv.new(
        Bool, Bit01, bool_to_bit, bit_to_bool,
        {b} => if (b) { t } else { t },
        {n} => if (is_zero(n)) { t } else { t })
      bool_bit_path : Path(Type_0, Bool, Bit01) := Equiv.to_path(Bool, Bit01, bool_bit_equiv)
      bit_flip : Bit01 -> Bit01 := {n} => if (is_zero(n)) { 1 } else { 0 }
      not_vs_bit_flip : Path(Bool -> Bool, not, Equiv.conjugate(Bool, Bit01, bool_bit_equiv, bit_flip)) := {b} => if (b) { t } else { t }

      tot_path : TotalType_0 := Path(Nat -> Nat, {n} => n, {n} => n)
    `
    expect(load(good)).not.toThrow()

    expect(load(`bad_funext : Path(Nat -> Nat, {n} => n, {n} => succ(n)) := {_n} => t`))
      .toThrow(/failing entry: bad_funext \(/)

    expect(load(`bad_promote : {f : Bool -> Bool, g : Bool -> Bool, p : Path(Bool -> Bool, f, g)} -> Eq(f, g) :=> t`))
      .toThrow(/failing entry: bad_promote \(/)

    expect(load(`
      open use "${LIB}/eq.disp"
      Bit01 := Data({n} => n == 0 || n == 1)
      bit_to_bool : Bit01 -> Bool := {n} => if (n == 0) { false } else { true }
      bad_equiv : Equiv(Bool, Bit01) := Equiv.new(Bool, Bit01, {_} => 0, bit_to_bool, {b} => if (b) { t } else { t }, {n} => if (n == 0) { t } else if (n == 1) { t } else { t })
    `)).toThrow(/failing entry: bad_equiv \(/)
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
      eq_qed : Eq(1, 1) := qed
      unit_ok : Unit := unit
      opt_or_else_ok : Eq(Option.unwrap_or_else(None, {_u} => 7), 7) := qed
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

  it("surface sugars: grouped binders, [A] Implicit, <-> / <->[T] Path, (a, b) / * / +, and comma match arms", () => {
    const good = `
      open use "${LIB}/either.disp"

      // Distributivity & round-trip Eq laws using all 5 sugars together
      distribute : [A, B, C] -> {p : A * (B + C)} -> (A * B) + (A * C) :=>
        match p.snd { Either.Left(b) => Either.Left((p.fst, b)), Either.Right(c) => Either.Right((p.fst, c)) }

      undistribute : [A, B, C] -> {e : (A * B) + (A * C)} -> A * (B + C) :=>
        match e { Either.Left(ab) => (ab.fst, Either.Left(ab.snd)), Either.Right(ac) => (ac.fst, Either.Right(ac.snd)) }

      left_inv : {p : Bool * (Nat + Bool)} -> Eq(undistribute(distribute(p)), p) :=>
        match p.snd { Either.Left(_b) => t, Either.Right(_c) => t }

      right_inv : {e : (Bool * Nat) + (Bool * Bool)} -> Eq(distribute(undistribute(e)), e) :=>
        match e { Either.Left(_ab) => t, Either.Right(_ac) => t }

      // Explicit carrier override <->[T] and inferred Bool / function / pair paths
      fn_path : ({b} => not(not(b))) <->[Bool -> Bool] ({b} => b) := {b} => if (b) { t } else { t }
      bool_eq_path : {b : Bool} -> (not(not(b)) == b) <-> true :=> if (b) { t } else { t }
      pair_swap : {p : Bool * Nat} -> ((p.fst, p.snd) <-> p) :=> pair(t, t)
    `
    expect(load(good)).not.toThrow()

    expect(load(`
      bad_path : {n : Nat} -> succ(n) <-> n :=> t
    `)).toThrow(/failing entry: bad_path \(/)

    expect(load(`
      uninferrable : t <-> t := t
    `)).toThrow(/cannot infer type for '<->'/)
  }, 120000)

  it("List and recursive Enum fields fail closed on unsupported stem formers and check Pair fields recursively", () => {
    // List(P) must reject non-predicate stem formers (Pi, Univ) rather than accepting arbitrary elements
    expect(load(`bad_fn_list : List(Nat -> Nat) := [0, false]`)).toThrow(/failing entry: bad_fn_list \(/)
    expect(load(`bad_ty_list : List(Type_0) := [0, false]`)).toThrow(/failing entry: bad_ty_list \(/)

    // Recursive Enum with a Pair field must check both components recursively
    const pairEnum = `
      export Enum.new("PairList", Enum.fix({Self} => <
        Nil
        Cons : [Pair(Nat, Bool), Self]
      >))
    `
    expect(load(`${pairEnum}\nok_pl : PairList := PairList.Cons(pair(1, true), PairList.Nil)`)).not.toThrow()
    expect(load(`${pairEnum}\nbad_pl : PairList := PairList.Cons(pair(false, 1), PairList.Nil)`))
      .toThrow(/failing entry: bad_pl \(/)

    // Recursive Enum with an unsupported Pi field must fail closed instead of accepting garbage
    expect(load(`
      export Enum.new("FnList", Enum.fix({Self} => <
        Nil
        Cons : [Nat -> Nat, Self]
      >))
      bad_fl : FnList := FnList.Cons(0, FnList.Nil)
    `)).toThrow(/bad_fl \(/)

    // Wait-types: Eq and Pair/Sigma are directly runnable predicates (work in Refine, List, etc.)
    expect(load(`
      DiagNat := Refine(Pair(Nat, Nat), {p} => p.fst == p.snd)
      ok_diag : DiagNat := pair(2, 2)
      ok_pairs : List(Pair(Nat, Bool)) := [pair(1, true), pair(2, false)]
      ok_eqs : List(Eq(1, 1)) := [t, t]
    `)).not.toThrow()
    expect(load(`
      DiagNat := Refine(Pair(Nat, Nat), {p} => p.fst == p.snd)
      bad_diag : DiagNat := pair(1, 2)
    `)).toThrow(/failing entry: bad_diag \(/)
    // Nested Pi inside a runtime Pair predicate must fail closed to false
    expect(load(`
      bad_pair_fn : List(Pair(Nat, Nat -> Nat)) := [pair(1, {n} => n)]
    `)).toThrow(/failing entry: bad_pair_fn \(/)
  }, 120000)

  it("W-types (WList over functions/types, Free effect trees) and effect-row checking tiers check and reject soundly", () => {
    const good = `
      // WList holds functions (Type_0) and types (Type_1), and supports W-structural recursion
      wlist_fn_ty : Type_0 := WList(Nat -> Nat)
      wlist_ty_ty : Type_1 := WList(Type_0)
      wlist_poly : {A : Type_0} -> Type_0 := {A} => WList(A)
      fn_list : WList(Nat -> Nat) := wcons({n} => succ(n), wcons({n} => n, wnil))
      ty_list : WList(Type_0) := wcons(Nat, wcons(Nat -> Nat, wnil))
      rec wlen_fn : {xs : WList(Nat -> Nat)} -> Nat :=>
        if (xs.fst.fst) { succ(wlen_fn(xs.snd(t))) } else { 0 }

      // Infinitely-branching Free algebraic effect tree (Ask : Unit -> Nat) + checked total handler
      AskFree := Free(Unit, {_op} => Nat, Nat)
      ask_prog : AskFree := eff_op(t, {n} => eff_pure(succ(n)))
      rec handle_ask : {p : AskFree} -> Nat :=>
        if (p.fst.fst) { handle_ask(p.snd(3)) } else { p.fst.snd }

      // Coinductive W-type is uninhabited: W(Unit, {_} => Unit) -> Empty
      WInf := W(Unit, {_} => Unit)
      rec winf_empty : {x : WInf} -> Empty :=> winf_empty(x.snd(t))
    `
    expect(load(good)).not.toThrow()

    // Non-fork W value gives a clear W diagnostic
    expect(load(`bad_w : WList(Nat) := 0`)).toThrow(/failing entry: bad_w \(expected sup\(a, f\) pair for W/)

    // Non-decreasing W-recursion is rejected
    expect(load(`
      rec w_loop : {xs : WList(Nat)} -> Nat :=> w_loop(xs)
    `)).toThrow(/failing entry: w_loop \(/)

    // Checking effect-row tiers via `seed_row` (direct `t0-root` provenance): ROW_PURE < ROW_BASE < ROW_IND < ROW_FULL
    expect(load(`
      let elab_settings := cons(pair("seed_row", ROW_PURE), elab_settings)
      ok_nat : Nat := 3
      ok_eq : Eq(1, 1) := t
      ok_pair : Pair(Nat, Bool) := pair(1, true)
    `)).not.toThrow()

    expect(load(`
      let elab_settings := cons(pair("seed_row", ROW_PURE), elab_settings)
      no_pi : Nat -> Nat := {n} => succ(n)
    `)).toThrow(/failing entry: no_pi \(/)

    expect(load(`
      let elab_settings := cons(pair("seed_row", ROW_BASE), elab_settings)
      ok_pi : Nat -> Nat := {n} => succ(n)
      ok_u : Type_1 := Type_0
    `)).not.toThrow()

    expect(load(`
      let elab_settings := cons(pair("seed_row", ROW_BASE), elab_settings)
      rec no_ind : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(no_ind(nat_pred(n))) }
    `)).toThrow(/failing entry: no_ind \(/)

    expect(load(`
      let elab_settings := cons(pair("seed_row", ROW_IND), elab_settings)
      rec ok_ind : {n : Nat} -> Nat :=> if (is_zero(n)) { 0 } else { succ(ok_ind(nat_pred(n))) }
    `)).not.toThrow()

    expect(load(`
      let elab_settings := cons(pair("seed_row", ROW_IND), elab_settings)
      no_w : WList(Nat) := wnil
    `)).toThrow(/failing entry: no_w \(/)

    // Custom List(Cap) row: Pi without Univ
    expect(load(`
      let elab_settings := cons(pair("seed_row", [Cap.Pi]), elab_settings)
      ok_pi : Nat -> Nat := {n} => succ(n)
    `)).not.toThrow()

    expect(load(`
      let elab_settings := cons(pair("seed_row", [Cap.Pi]), elab_settings)
      no_u : Type_1 := Type_0
    `)).toThrow(/failing entry: no_u \(/)

    // Order-independent (commutative) capability rows under open effect unions
    expect(load(`
      let elab_settings := cons(pair("seed_row", [Cap.W, Cap.Pi]), elab_settings)
      ok_w1 : WList(Nat) := wnil
    `)).not.toThrow()

    expect(load(`
      let elab_settings := cons(pair("seed_row", [Cap.Pi, Cap.W]), elab_settings)
      ok_w2 : WList(Nat) := wnil
    `)).not.toThrow()
  }, 120000)

  it("Enum.idx, Enum.with_tags, and file-wide elab_settings enum_tag check cleanly with numeral-tagged match", () => {
    const good = `
      // Explicit Enum.idx (0, 1, 2)
      export Enum.idx("Dir", < Up, Down, Left : [Nat] >)
      dir_tag0 : Eq(Dir.Up, pair(0, t)) := t
      dir_tag2 : Eq(Dir.Left(3), pair(2, 3)) := t
      dir_val : {d : Dir} -> Nat :=>
        match d {
          Dir.Up => 0,
          Dir.Down => 1,
          Dir.Left(n) => succ(n),
        }
      dir_elim_ok : Eq(Dir_elim(Dir.Left(2), 0, 1, {n} => succ(n)), 3) := t

      // Custom tagger via Enum.with_tags (offset by 2: 2, 3)
      export Enum.with_tags({_n, i} => succ(succ(i)), "StemTag", < SPi : [Nat], SUniv : [Nat] >)
      stem_tag0 : Eq(StemTag.SPi(1), pair(2, 1)) := t
      stem_tag1 : Eq(StemTag.SUniv(0), pair(3, 0)) := t
      stem_read : {s : StemTag} -> Nat :=>
        match s {
          StemTag.SPi(n) => n,
          StemTag.SUniv(k) => succ(k),
        }

      // File-wide elab_settings: Enum.new and Enum.poly inherit "idx"
      let elab_settings := cons(pair("enum_tag", "idx"), elab_settings)
      export Enum.new("TinyExpr", Enum.fix({Self} => < Lit : [Nat], Inc : [Self] >))
      expr_tag : Eq(TinyExpr.Inc(TinyExpr.Lit(1)), pair(1, pair(0, 1))) := t
      rec eval_tiny : {e : TinyExpr} -> Nat :=>
        match e {
          TinyExpr.Lit(n) => n,
          TinyExpr.Inc(x) => succ(eval_tiny(x)),
        }
      export Enum.new("IdxOpt", {A} => < None, Some : [A] >)
      opt_tag : Eq(IdxOpt.Some(4), pair(1, 4)) := t
      opt_or0 : {o : IdxOpt(Nat)} -> Nat :=>
        match o {
          IdxOpt.None => 0,
          IdxOpt.Some(n) => n,
        }
      export Enum.idx("IdxTree", {A} => Enum.fix({Self} => < Leaf, Node : [A, Self, Self] >))
      idx_tree_tag : Eq(IdxTree.Node(5, IdxTree.Leaf, IdxTree.Leaf), pair(1, pair(5, pair(pair(0, t), pair(0, t))))) := t
      rec idx_tree_rdepth : {tr : IdxTree(Nat)} -> Nat :=>
        match tr {
          IdxTree.Leaf => 0,
          IdxTree.Node(_v, _l, r) => succ(idx_tree_rdepth(r)),
        }
      idx_tree_ok : Eq(idx_tree_rdepth(IdxTree.Node(2, IdxTree.Leaf, IdxTree.Node(3, IdxTree.Leaf, IdxTree.Leaf))), 2) := t
    `
    expect(load(good)).not.toThrow()

    // Ambiguous unqualified variant across string-tagged and numeral-tagged enums must error when scrutinee type is uninformative
    expect(load(`
      export Enum.new("StrE", < Same >)
      export Enum.idx("IdxE", < Same >)
      bad_match : {x : Any} -> Nat :=> match x { Same => 0, _ => 1 }
    `)).toThrow(/ambiguous variant 'Same'/)
  }, 120000)

  it("named-field Enum.new variants and native Effect.new + Handler combinators check and run cleanly", () => {
    const good = `
      // Named-field enum variants: positional + named-arg construction, checked match, nested tuple destructuring
      export Enum.new("Shape", <
        Empty,
        Rect : { width : Nat, height : Nat },
        Tagged : { label : Bool, dims : Pair(Nat, Nat) },
      >)
      r_pos : Shape := Shape.Rect(3, 4)
      r_kw  : Shape := Shape.Rect({ height := 4, width := 3 })
      r_eq  : Eq(r_pos, r_kw) := t
      r_area_w : {s : Shape} -> Nat :=>
        match s {
          Shape.Empty => 0,
          Shape.Rect(w, _h) => w,
          Shape.Tagged(_b, (w, _h)) => w,
        }
      r_tag_ok : Eq(r_area_w(Shape.Tagged({ dims := pair(5, 6), label := true })), 5) := t

      // Native Effect.new + Handler.state + Handler.peeler + Handler.pipe (zero TS handler sugar)
      export Effect.new("State", <
        Get : {} -> Nat,
        Put : { val : Nat } -> Tree,
      >)
      export Effect.idx("Log", <
        Emit : Nat -> Tree,
      >)

      state_h := {init} => Handler.state(init, {r, s} => pair(r, s), {op, s, resume} =>
        match op {
          State.Get => resume(s, s),
          State.Put(n) => resume(t, n),
          _ => pair(t, s),
        }
      )
      log_peel := Handler.peeler({op, k} =>
        match op {
          Log.Emit(n) => t({ _ <- State.Put(n); k(t) }),
          _ => t,
        }
      )
      prog :: Eff := {
        x <- State.Get
        _ <- State.Put({ val := succ(x) })
        y <- State.Get
        Eff.pure(pair(x, y))
      }
      prog_log :: Eff := {
        _ <- Log.Emit(4)
        x <- State.Get
        Eff.pure(x)
      }
      eff_state_ok : Eq(prog.handle(state_h(5)), pair(pair(5, 6), 6)) := t
      eff_peel_ok  : Eq(prog_log.handle(Handler.pipe(log_peel, state_h(0))), pair(4, 4)) := t
    `
    expect(load(good)).not.toThrow()

    // Named-field enum rejects ill-typed named payload (`false` is stem(leaf), not a Nat)
    expect(load(`
      export Enum.new("Shape", < Rect : { width : Nat, height : Nat } >)
      bad_rect : Shape := Shape.Rect({ height := false, width := 3 })
    `)).toThrow(/failing entry: bad_rect \(/)
  }, 120000)

  it("Enum/Effect unions via '+', Prism lifting, Equiv/Either transport, open recursion, and collision failure", () => {
    const good = `
      open use "${LIB}/either.disp"
      open use "${LIB}/nat.disp"

      // 1. Flat enum union via '+' + zero-cost identity Prism + inline extension
      export Enum.new("Color", < Red, Green >)
      export Enum.new("Shape", < Circle : [Nat], Box : [Nat, Nat] >)
      export Enum.new("ColorOrShape", Color.schema + Shape.schema)
      export Enum.new("ExtColor", Color.schema + < Cyan, Magenta >)
      export Enum.new("BigColor", ExtColor.schema + < Yellow >)

      // Name-tagged disjoint union has zero-cost identity injection
      p_col := Enum.prism(Color.schema, ColorOrShape.schema)
      p_shp := Enum.prism(Shape.schema, ColorOrShape.schema)
      p_big := Enum.prism(Color.schema, BigColor.schema)
      inj_id_ok : Eq(Prism.inj(p_col)(Color.Red), ColorOrShape.Red) := t
      proj_hit  : Eq(Prism.proj(p_col)(ColorOrShape.Green), t(Color.Green)) := t
      proj_miss : Eq(Prism.proj(p_col)(ColorOrShape.Circle(5)), t) := t
      trans_ok  : Eq(Prism.proj(p_big)(BigColor.Red), t(Color.Red)) := t

      // Lift Color-only consumer & endomorphism onto ColorOrShape via Prism
      color_code := {c} => match c { Color.Red => 1, Color.Green => 2 }
      flip_color := {c} => match c { Color.Red => Color.Green, Color.Green => Color.Red }
      cs_code := Prism.handle(p_col, color_code, {_other} => 99)
      cs_flip := Prism.map_endo(p_col, flip_color)
      prism_lift_ok : Eq(
        pair(cs_code(ColorOrShape.Green), cs_code(ColorOrShape.Circle(3))),
        pair(2, 99)
      ) := t
      prism_endo_ok : Eq(
        pair(cs_flip(ColorOrShape.Red), cs_flip(ColorOrShape.Circle(3))),
        pair(ColorOrShape.Green, ColorOrShape.Circle(3))
      ) := t

      // 2. '+' on types still builds Either(A, B), and Enum.either_equiv bridges Either <-> flat union
      e_either := Enum.either_equiv(Color.schema, Shape.schema, ColorOrShape.schema)
      either_to := e_either.fst
      either_from := e_either.snd.fst
      either_val : Color + Shape := Either.Left(Color.Red)
      either_rt_ok : Eq(
        pair(either_to(either_val), either_from(ColorOrShape.Circle(4))),
        pair(ColorOrShape.Red, Either.Right(Shape.Circle(4)))
      ) := t

      // 3. Reordering & re-tagging Equiv (name <-> idx, A+B <-> B+A)
      export Enum.idx("ShapeOrColorIdx", Shape.schema + Color.schema)
      e_retag := Enum.equiv(ColorOrShape.schema, ShapeOrColorIdx.schema)
      retag_to := e_retag.fst
      retag_from := e_retag.snd.fst
      equiv_rt_ok : Eq(
        pair(retag_from(retag_to(ColorOrShape.Red)), retag_from(retag_to(ColorOrShape.Box(2, 3)))),
        pair(ColorOrShape.Red, ColorOrShape.Box(2, 3))
      ) := t

      // 4. Explicit Enum.prefix resolves colliding variant names while preserving Prism provenance
      export Enum.idx("OpA", < Check : [Nat], Done >)
      export Enum.idx("OpB", < Check : [Bool], Ping >)
      export Enum.idx("OpAB", Enum.prefix("A", OpA.schema) + Enum.prefix("B", OpB.schema))
      p_opa := Enum.prism(OpA.schema, OpAB.schema)
      p_opb := Enum.prism(OpB.schema, OpAB.schema)
      prefix_prism_ok : Eq(
        pair(Prism.inj(p_opa)(OpA.Check(7)), Prism.inj(p_opb)(OpB.Check(true))),
        pair(OpAB.A_Check(7), OpAB.B_Check(true))
      ) := t
      prefix_proj_ok : Eq(
        pair(Prism.proj(p_opb)(OpAB.B_Ping), Prism.proj(p_opb)(OpAB.A_Done)),
        pair(t(OpB.Ping), t)
      ) := t

      // 5. Open-recursive enum union (Expression Problem): ties Self across both schemas
      export Enum.new("ExprA", Enum.fix({Self} => < Lit : [Nat], Add : [Self, Self] >))
      export Enum.new("ExprB", Enum.fix({Self} => < Inc : [Self] >))
      export Enum.new("ExprAB", ExprA.schema + ExprB.schema)
      rec eval_expr : ExprAB -> Nat := {e} => match e {
        ExprAB.Lit(n) => n,
        ExprAB.Add(a, b) => Nat.add(eval_expr(a), eval_expr(b)),
        ExprAB.Inc(x) => succ(eval_expr(x)),
      }
      open_rec_ok : Eq(eval_expr(ExprAB.Add(ExprAB.Inc(ExprAB.Lit(2)), ExprAB.Lit(3))), 6) := t

      // 6. Effect union via '+' + Prism.lift_eff (no manual namespaces!)
      export Effect.idx("AskEff", < Ask : {} -> Nat >)
      export Effect.idx("TellEff", < Tell : Nat -> Tree >)
      export Effect.idx("AskTellEff", AskEff.schema + TellEff.schema)
      p_ask  := Enum.prism(AskEff.schema, AskTellEff.schema)
      p_tell := Enum.prism(TellEff.schema, AskTellEff.schema)
      eff_union_prog :: Eff := {
        a <- Prism.lift_eff(p_ask, AskEff.Ask)
        _ <- Prism.lift_eff(p_tell, TellEff.Tell(succ(a)))
        Eff.pure(a)
      }
      ask_tell_h := {env_v} => Handler.state(0, {r, acc} => pair(r, acc), {op, acc, resume} =>
        match op {
          AskTellEff.Ask => resume(env_v, acc),
          AskTellEff.Tell(n) => resume(t, n),
          _ => pair(t, acc),
        }
      )
      eff_union_ok : Eq(eff_union_prog.handle(ask_tell_h(9)), pair(9, 10)) := t
    `
    expect(load(good)).not.toThrow()

    // Duplicate variant name fails closed and asks for Enum.prefix
    expect(load(`
      export Enum.new("DupA", < Check : [Nat] >)
      export Enum.new("DupB", < Check : [Bool] >)
      export Enum.new("DupAB", DupA.schema + DupB.schema)
    `)).toThrow(/Enum\.merge: duplicate variant 'Check'/)

    // Mixing a schema and a non-schema with '+' fails cleanly
    expect(load(`
      export Enum.new("OnlyA", < Foo >)
      bad_mix := OnlyA.schema + Nat
    `)).toThrow(/cannot combine an enum\/effect schema with a non-schema/)

    // Non-bijective Enum.equiv and Enum.either_equiv return clean EquivError tags
    expect(load(`
      export Enum.new("SubE", < A >)
      export Enum.new("SupE", < A, B >)
      bad_eq := Enum.equiv(SubE.schema, SupE.schema)
      bad_ei := Enum.either_equiv(SubE.schema, SubE.schema, SupE.schema)
      eq_err_ok : Eq(pair(bad_eq.fst, bad_ei.fst), pair("EquivError", "EquivError")) := t
    `)).not.toThrow()
  }, 120000)

  it("kernel-agnostic typeset preconfigs (`lib/typeset.disp`): verifies `core/sym_machine.disp` under ROW_FULL, ROW_BASE, and T_1 certified kernels", () => {
    const CORE = join(process.cwd(), "core")
    // 1. Default typeset (`ROW_FULL`, direct `t0-root`)
    expect(() => parseProgram(
      `open use "${CORE}/sym_machine.disp" {}\n`,
      join(CORE, "sym_full_check.disp"),
      { session },
    )).not.toThrow()

    // 2. Minimal `ROW_BASE` preconfig (direct `t0-root` without Universe/Ind/W)
    expect(() => parseProgram(
      `open use raw "${LIB}/surface.disp"\nlet base_k := use raw "${LIB}/typeset.disp" { ROW := ROW_BASE }\nopen use "${CORE}/sym_machine.disp" { K := base_k }\n`,
      join(CORE, "sym_base_check.disp"),
      { session },
    )).not.toThrow()

    // 3. `T_1` certified kernel preconfig (`guard_mod_cert`)
    expect(() => parseProgram(
      `open use "${LIB}/surface.disp"\nopen use "${LIB}/option.disp"\nopen use "${LIB}/cert.disp"\nlet t1_k := use raw "${LIB}/typeset.disp" { CERT := Some(guard_mod_cert) }\nopen use "${CORE}/sym_machine.disp" { K := t1_k }\n`,
      join(CORE, "sym_t1_check.disp"),
      { session },
    )).not.toThrow()
  }, 120000)

  it("Early algebraic effect (`lib/early.disp`): unifies let?/unless/scoped-return, tuple `<-`, and `+` / Prism composition", () => {
    const good = `
      open use "${LIB}/std.disp"

      // 1. Flat early-exit functions verified symbolically by core/kernel.disp:
      //    tuple <-, Early.unwrap, Early.unless, Early.ret, and Early.unwrap_ok
      sum_pair_unless : Option(Pair(Nat, Nat)) -> Nat := {op} => Early.run({
        (a, b) <- Early.unwrap(op, 0)
        _ <- Early.unless(not(is_zero(a)), 10)
        Eff.pure(Nat.add(a, b))
      })

      check_ret : Nat -> Nat := {n} => Early.run({
        _ <- if (is_zero(n)) { Early.ret(9) } else { Eff.pure(unit) }
        Eff.pure(succ(n))
      })

      combine_res : Option(Nat) -> Result(Nat, Bool) -> Nat := {op, res} => Early.run({
        a <- Early.unwrap(op, 0)
        c <- Early.unwrap_ok(res, {flag} => if (flag) { 20 } else { 30 })
        Eff.pure(Nat.add(a, c))
      })

      early_ok      : Eq(sum_pair_unless(Some((2, 3))), 5) := qed
      early_none    : Eq(sum_pair_unless(None), 0) := qed
      early_unless  : Eq(sum_pair_unless(Some((0, 3))), 10) := qed
      early_ret0    : Eq(check_ret(0), 9) := qed
      early_ret1    : Eq(check_ret(4), 5) := qed
      early_res_ok  : Eq(combine_res(Some(2), Ok(4)), 6) := qed
      early_err_t   : Eq(combine_res(Some(2), Err(true)), 20) := qed
      early_err_f   : Eq(combine_res(Some(2), Err(false)), 30) := qed

      // 2. Composing Early with a Log effect via '+' schema merge and Prism lifting
      export Effect.idx("TickOp", < Tick : Nat -> Tree >)
      export Effect.idx("TickEarly", TickOp.schema + Early.schema)
      p_tick  := Enum.prism(TickOp.schema, TickEarly.schema)
      p_early := Enum.prism(Early.schema, TickEarly.schema)

      tick_or_abort := {flag} => {
        _ <- Prism.lift_eff(p_tick, TickOp.Tick(1))
        _ <- Prism.lift_eff(p_early, Early.unless(flag, 42))
        _ <- Prism.lift_eff(p_tick, TickOp.Tick(2))
        Eff.pure(7)
      }
      tick_early_h := Handler.state(0, {r, acc} => pair(r, acc), {op, acc, resume} =>
        match op {
          TickEarly.Tick(n) => resume(unit, Nat.add(acc, n))
          TickEarly.Exit(v) => pair(v, acc)
          _ => pair(unit, acc)
        }
      )
      comp_pass  : Eq(Eff.handle(tick_or_abort(true), tick_early_h), pair(7, 3)) := qed
      comp_abort : Eq(Eff.handle(tick_or_abort(false), tick_early_h), pair(42, 1)) := qed
    `
    expect(load(good)).not.toThrow()

    // Negative check: an Early.Exit with the wrong return type is caught symbolically!
    expect(load(`
      open use "${LIB}/std.disp"
      bad_early : Option(Nat) -> Nat := {op} => Early.run({
        a <- Early.unwrap(op, false)
        Eff.pure(succ(a))
      })
    `)).toThrow(/failing entry: bad_early \(/)
  }, 120000)

  it("per-field {Self} staging checks container-recursive Enum.fix schemas (List, Pair, poly, idx) and rejects bad elements", () => {
    const good = `
      export Enum.new("MiniJson", Enum.fix({Self} => <
        Null
        Bool : [Bool]
        Num  : [Nat]
        Arr  : [List(Self)]
        Obj  : [List(Pair(List(Nat), Self))]
      >))
      j_null : MiniJson := MiniJson.Null
      j_arr  : MiniJson := MiniJson.Arr([MiniJson.Null, MiniJson.Num(2), MiniJson.Arr([MiniJson.Bool(true)])])
      j_obj  : MiniJson := MiniJson.Obj([pair("k", MiniJson.Num(1)), pair("v", MiniJson.Arr([MiniJson.Null]))])

      export Enum.new("Rose", {A} => Enum.fix({Self} => <
        RLeaf : [A]
        RNode : [A, List(Self)]
      >))
      r_ok : Rose(Nat) := Rose.RNode(1, [Rose.RLeaf(2), Rose.RNode(3, [])])

      export Enum.idx("IdxArr", Enum.fix({Self} => <
        Leaf
        Arr : [List(Self)]
      >))
      ia_ok : IdxArr := IdxArr.Arr([IdxArr.Leaf, IdxArr.Arr([])])
      ia_tag : Eq(IdxArr.Arr([IdxArr.Leaf]), pair(1, [pair(0, t)])) := t
    `
    expect(load(good)).not.toThrow()

    expect(load(`
      export Enum.new("MiniJson", Enum.fix({Self} => <
        Null
        Num : [Nat]
        Arr : [List(Self)]
        Obj : [List(Pair(List(Nat), Self))]
      >))
      bad_arr : MiniJson := MiniJson.Arr([MiniJson.Num(1), 99])
    `)).toThrow(/failing entry: bad_arr \(/)

    expect(load(`
      export Enum.new("MiniJson", Enum.fix({Self} => <
        Null
        Num : [Nat]
        Obj : [List(Pair(List(Nat), Self))]
      >))
      bad_obj : MiniJson := MiniJson.Obj([pair("k", 99)])
    `)).toThrow(/failing entry: bad_obj \(/)

    expect(load(`
      export Enum.new("InfTree", Enum.fix({Self} => <
        Leaf
        Branch : [Nat -> Self]
      >))
      bad_branch : InfTree := InfTree.Branch({_n} => InfTree.Leaf)
    `)).toThrow(/InfTree\.Branch \(/)
  }, 120000)

  it("verifyViaEffRoot reclaims seedEffRoot scratch nodes immediately after verifying each module", () => {
    const statsFn = (session as unknown as { stats?: () => { nodes?: number; free?: number } }).stats
    if (!session.beginScope || !session.endScope || !statsFn) return
    const dir = mkdtempSync(join(tmpdir(), "disp-eff-scope-"))
    try {
      const warmMod = join(dir, "warm.disp")
      writeFileSync(warmMod, `open use "${LIB}/surface.disp"\nopen use "${LIB}/nat.disp"\nw : Nat := 0\n`)
      parseProgram(`open use "${warmMod}"\n`, join(dir, "warm_root.disp"), { session, verifyReplay: true })

      const before = statsFn.call(session)
      const beforeLive = (before.nodes ?? 0) - (before.free ?? 0)

      const proofMod = join(dir, "proof_scope.disp")
      writeFileSync(
        proofMod,
        `open use "${LIB}/surface.disp"
open use "${LIB}/nat.disp"
rec my_add : {a : Nat, b : Nat} -> Nat :=>
  if (is_zero(a)) { b } else { succ(my_add(nat_pred(a), b)) }
rec my_add_zero : {a : Nat} -> Eq(my_add(a, 0), a) :=>
  if (is_zero(a)) { qed } else { my_add_zero(nat_pred(a)) }
rec my_add_succ : {a : Nat, b : Nat} -> Eq(my_add(a, succ(b)), succ(my_add(a, b))) :=>
  if (is_zero(a)) { qed } else { my_add_succ(nat_pred(a), b) }
`,
      )
      parseProgram(`open use "${proofMod}"\n`, join(dir, "proof_root.disp"), { session, verifyReplay: true })

      const after = statsFn.call(session)
      const afterLive = (after.nodes ?? 0) - (after.free ?? 0)
      const retainedDelta = afterLive - beforeLive
      // Without scoping `seedEffRoot`, verifying these 3 recursive Nat entries retains ~477k scratch nodes.
      // With `verifyViaEffRoot` scoped around both `seedCertGen` and `seedEffRoot`, only the module exports survive.
      expect(retainedDelta).toBeLessThan(100_000)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120000)
})
