// Host-side pins for the guard layer's REJECTIONS (a guard refusal is a load
// failure, so it can only be asserted from outside the module). The positive
// lifecycle lives in archive/live-kernel/tests/guards.test.disp. These cases
// pin DRIVER machinery against the archived live kernel's relation/license
// library; the promoted kernel's guard protocol is pinned in lib/kernel/.

import { describe, it, expect, beforeAll, beforeEach, afterEach, afterAll } from "vitest"
import { join } from "node:path"
import { parseProgram, collectSessionRoots } from "../src/compile.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import { loadMemoCache, primaryMemoCacheDir, saveMemoCache } from "../src/eval/memo-cache.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const HERE = join(process.cwd(), "lib/tests/_guards_host.disp")
const ARCHIVE_MEMO = "memo-archive.bin"
const K = `open use "../../archive/live-kernel/kernel/prelude.disp"
open use "../../archive/live-kernel/std/relation.disp"
`
type ScopedSession = Session<Tree> & {
  beginScope?(): void
  endScope?(keep: Tree[]): void
  clearCaches?(): void
  dispose?(): void
}
const makeSession = () =>
  getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName)
    .createSession() as unknown as ScopedSession

describe("guard layer rejections", () => {
  // One shared native-backend session per kernel block (the disp.test.ts pattern):
  // the kernel is elaborated once, per-test scratch is reclaimed via beginScope/endScope,
  // and the archived kernel's arena is disposed before the promoted-kernel block runs.
  let session!: ScopedSession
  const run = (src: string) => parseProgram(src, HERE, { session })
  beforeAll(() => {
    session = makeSession()
    loadMemoCache(session, { exactName: ARCHIVE_MEMO, recordCosts: true })
  })
  beforeEach(() => { session.beginScope?.() })
  afterEach(() => {
    if (session.endScope) session.endScope(collectSessionRoots(session))
    else session.clearCaches?.()
  })
  afterAll(() => {
    saveMemoCache(session, join(primaryMemoCacheDir(), ARCHIVE_MEMO))
    session.dispose?.()
  })
  it("freeze refuses rebinds", () => {
    expect(() => run(K + `guard(freeze) V : Nat := 3\nV : Nat := 4\n`))
      .toThrow(/rejected by its guard/)
  }, 300000)

  it("a licensed name refuses a plain (credential-less) rebind", () => {
    expect(() => run(K + `guard(license_guard((eq_relation(Nat)).rel)) n : Nat := 3\nn : Nat := 4\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("a lying proof is rejected", () => {
    expect(() => run(K + `guard(license_guard((eq_relation(Nat)).rel)) m : Nat := 3\nm : Nat := { new := 4; proof := refl }\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("an honest payload rebind passes", () => {
    expect(() => run(K + `guard(license_guard((eq_relation(Nat)).rel)) k : Nat := 3\nk : Nat := { new := 3; proof := refl }\ntest k = 3\n`))
      .not.toThrow()
  }, 120000)

  it("license_guard_deriv: a derivation with mismatched endpoints is rejected", () => {
    // The rule relates id to succ; the rebind proposes succ∘succ, so check_deriv
    // computes false (tree_eq at the rule instance's rhs) and the load fails.
    expect(() => run(K + `open use "../../archive/live-kernel/std/deriv.disp"
guard(license_guard_deriv(cons({_} => pair({n} => n, {n} => succ(n)), nil), nil)) g : Arrow(Nat, Nat) := ({n} => n)
g := { new := ({n} => succ(succ(n))) ; deriv := (d_rule(0, t)) }
`)).toThrow(/rejected by its guard/)
  }, 120000)

  it("two_face_guard: a worker that fails a constructor obligation is rejected", () => {
    // The zero obligation demands Eq Nat 0 (succ 0); refl cannot close it, so the
    // rebind fails the load (the shift-shaped attack that the pointwise license
    // accepts — probe_license_sr — dies here at the concrete face).
    expect(() => run(K + `let NatRB := {u, v} => Eq(Nat, u, v)
guard(two_face_guard(PositiveFnCoverage(Nat, NatRB))) f : Arrow(Nat, Nat) := ({n} => n)
f := { fast := ({n} => succ(n)) ; proof := { zero := refl; succ := ({k} => {_ih} => refl) } }
`)).toThrow(/rejected by its guard/)
  }, 120000)

  it("ownership is not surrendered (guard proposals refused)", () => {
    expect(() => run(K + `guard(license_guard((eq_relation(Nat)).rel)) p : Nat := 3\nguard(freeze) p : Nat := { new := 3; proof := refl }\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("shadowing default_guard changes the ambient policy for the scope", () => {
    expect(() => run(K + `let default_guard := freeze\nx : Nat := 3\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("`let` as a head makes the binding private (bound, not exported)", () => {
    const decls = run(K + `let p : Nat := 3\ntest p = 3\n`)
    expect(decls.some(d => d.kind === "Def" && d.name === "p")).toBe(false)
  }, 120000)

  it("shadowing `let` changes what the scope's lets mean (a let that exports)", () => {
    // `let` is an ordinary library value: rebind it to a decorator that leaves the
    // request public, and subsequent `let`s in the scope EXPORT. (The pristine
    // fast path only applies while `let` is tree-identical to the cut.disp value.)
    const decls = run(K
      + `let := {req} => { value := req.value; ty := req.ty; guard := req.guard; private := false }\n`
      + `let vis : Nat := 7\ntest vis = 7\n`)
    expect(decls.some(d => d.kind === "Def" && d.name === "vis")).toBe(true)
  }, 120000)

  it("the `test` marker is a value: shadowing it preprocesses equation lhs", () => {
    const testOf = (src: string) => {
      const t = run(K + src).find(d => d.kind === "Test")
      if (!t || t.kind !== "Test") throw new Error("missing test")
      return t
    }
    // Pristine marker: `test zero = succ(zero)` peels to zero vs succ zero — unequal.
    const pristine = testOf(`test zero = succ(zero)\n`)
    expect(session.equal!(pristine.lhs, pristine.rhs)).toBe(false)
    // Shadowed marker RUNS (no peel): lhs = succ zero — equal.
    const shadowed = testOf(`test := succ\ntest zero = succ(zero)\n`)
    expect(session.equal!(shadowed.lhs, shadowed.rhs)).toBe(true)
  }, 120000)
})

const P = `open use "../kernel/prelude.disp"\nopen use raw "../guards.disp"\nopen use raw "../ext/extensions.disp"\n`

describe("promoted kernel guard layer", () => {
  let session!: ScopedSession
  const run = (src: string) => parseProgram(src, HERE, { session })
  beforeAll(() => {
    session = makeSession()
    loadMemoCache(session)
  })
  beforeEach(() => { session.beginScope?.() })
  afterEach(() => {
    if (session.endScope) session.endScope(collectSessionRoots(session))
    else session.clearCaches?.()
  })
  afterAll(() => { session.dispose?.() })
  it("freeze refuses rebinds", () => {
    expect(() => run(P + `guard(freeze) V : Nat := 3\nV : Nat := 4\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("equiv_guard refuses a plain (credential-less) rebind", () => {
    expect(() => run(P + `guard(equiv_guard) n : Nat := 3\nn : Nat := 4\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("equiv_guard refuses a lying value proof", () => {
    expect(() => run(P + `guard(equiv_guard) m : Nat := 3\nm : Nat := { new := 4; proof := t }\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("equiv_guard accepts an honest value rebind", () => {
    expect(() => run(P + `guard(equiv_guard) k : Nat := 3\nk : Nat := { new := succ(succ(succ(zero))); proof := t }\ntest k = 3\n`))
      .not.toThrow()
  }, 120000)

  it("fn_equiv_guard rejects a bogus proof and the shift spoofing attack", () => {
    const setup = P + `
rec add_s := {a, b} => if (is_zero(a)) { b } else { succ(add_s(nat_pred(a), b)) }
rec dbl_f := {n} => if (is_zero(n)) { zero } else { succ(succ(dbl_f(nat_pred(n)))) }
guard(fn_equiv_guard(Nat)) dbl_g : Nat -> Nat := {n} => add_s(n, n)
`
    expect(() => run(setup + `dbl_g := { new := dbl_f; proof := {_n} => t }\n`))
      .toThrow(/rejected by its guard/)
    // Shift attack that previously fooled the archived live kernel's pointwise license_guard:
    // the evaluator-map kernel splits symbolic Nat into concrete 0 / succ(k), catching 0 != 1.
    expect(() => run(setup + `
dbl_shift := {n} => if (is_zero(n)) { 1 } else { dbl_f(n) }
dbl_g := { new := dbl_shift; proof := {n} => if (is_zero(n)) { t } else { t } }
`)).toThrow(/rejected by its guard/)
  }, 120000)

  it("fn_equiv_guard rejects lying `as` ascriptions and buggy list rewrites", () => {
    const setup = P + `guard(fn_equiv_guard(List(Tree))) my_rev : List(Tree) -> List(Tree) := reverse\n`
    expect(() => run(setup + `my_rev := { new := {xs} => xs; proof := {_xs} => t }\n`))
      .toThrow(/rejected by its guard/)
    // Attempting to inject an unproved lemma via `as(...)` is rejected because `as` checks its body.
    expect(() => run(setup + `
lie_pf := {xs} => as({xs : List(Tree)} -> Eq(xs, reverse(xs)), {_xs} => t)(xs)
my_rev := { new := {xs} => xs; proof := lie_pf }
`)).toThrow(/rejected by its guard/)
  }, 120000)

  it("ownership is not surrendered (guard proposals refused)", () => {
    expect(() => run(P + `guard(equiv_guard) p : Nat := 3\nguard(freeze) p : Nat := { new := 3; proof := t }\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("shadowing default_guard changes the ambient policy for the scope", () => {
    expect(() => run(P + `let default_guard := freeze\nx : Nat := 3\n`))
      .toThrow(/rejected by its guard/)
  }, 120000)

  it("shadowing `let` makes subsequent lets export publicly", () => {
    const decls = run(P
      + `let := {req} => mk_req(field(req, "value"), field(req, "ty"), field(req, "guard"), false, false)\n`
      + `let vis : Nat := 7\ntest vis = 7\n`)
    expect(decls.some(d => d.kind === "Def" && d.name === "vis")).toBe(true)
  }, 120000)

  it("open-splice reconciles verified_opt.disp and verified_opt.opt.disp in BOTH orders", () => {
    const getBinding = (src: string, name: string) => {
      const d = run(src).find(x => x.kind === "Def" && x.name === name)
      if (!d || d.kind !== "Def") throw new Error(`missing ${name}`)
      return d.tree
    }
    const specRev = getBinding(`open use "../kernel/tests/verified_opt.disp"\n`, "rev")
    const optRev = getBinding(`open use "../kernel/tests/verified_opt.opt.disp"\n`, "rev")
    expect(session.equal!(specRev, optRev)).toBe(false)

    // Order 1: spec then opt -> opt wins
    const order1 = getBinding(`open use "../kernel/tests/verified_opt.disp"\nopen use "../kernel/tests/verified_opt.opt.disp"\n`, "rev")
    expect(session.equal!(order1, optRev)).toBe(true)

    // Order 2: opt then spec -> opt STILL wins (late-arriving spec does not overwrite licensed upgrade)
    const order2 = getBinding(`open use "../kernel/tests/verified_opt.opt.disp"\nopen use "../kernel/tests/verified_opt.disp"\n`, "rev")
    expect(session.equal!(order2, optRev)).toBe(true)
  }, 180000)

  it("path_guard rejects non-equivalent, higher-order, pair, and quotient-violating rewrites", () => {
    // Ground / 1-arg function: `not` cannot be replaced by identity
    expect(() => run(P + `
guard(path_guard(Bool -> Bool)) f : Bool -> Bool := not
f := { new := {b} => b; proof := t }
`)).toThrow(/rejected by its guard/)

    // Higher-order function: `(Bool -> Bool) -> Bool`
    expect(() => run(P + `
guard(path_guard((Bool -> Bool) -> Bool)) ho : (Bool -> Bool) -> Bool := {h} => h(true) && h(false)
ho := { new := {h} => h(true) || h(false); proof := t }
`)).toThrow(/rejected by its guard/)

    // Pair-returning function with differing inner function component
    expect(() => run(P + `
guard(path_guard(Bool -> Pair(Bool -> Bool, Nat))) mk : Bool -> Pair(Bool -> Bool, Nat) := {b} =>
  if (b) { pair({x} => x, 1) } else { pair(not, 0) }
mk := { new := {b} => if (b) { pair(not, 1) } else { pair(not, 0) }; proof := t }
`)).toThrow(/rejected by its guard/)

    const mod2Setup = P + `
rec mod2 := {n} => if (is_zero(n)) { 0 } else if (is_zero(nat_pred(n))) { 1 } else { mod2(nat_pred(nat_pred(n))) }
`
    // Quotient-domain violation: candidate inspects `q` directly without `mod2`
    expect(() => run(mod2Setup + `
guard(path_guard(Quotient(Nat, mod2) -> Bool)) qf : Quotient(Nat, mod2) -> Bool := {q} => is_zero(mod2(q))
qf := { new := {q} => is_zero(q); proof := t }
`)).toThrow(/rejected by its guard/)

    // Quotient-codomain violation: `succ(n)` has opposite parity from `n`
    expect(() => run(mod2Setup + `
guard(path_guard(Nat -> Quotient(Nat, mod2))) qc : Nat -> Quotient(Nat, mod2) := {n} => n
qc := { new := {n} => succ(n); proof := t }
`)).toThrow(/rejected by its guard/)
  }, 180000)

  it("iso_guard and iso_guard_2 reject non-commuting, ill-typed, and bogus-equiv rewrites", () => {
    const bitSetup = P + `
Bit01 := Data({n} => if (is_leaf(n)) { true } else if (is_fork(n)) { if (is_leaf(n.fst)) { is_leaf(n.snd) } else { false } } else { false })
bool_to_bit := {b} => if (b) { 1 } else { 0 }
bit_to_bool := {n} => not(is_zero(n))
bool_bit_equiv := pair(bool_to_bit, pair(bit_to_bool, pair({b} => if (b) { t } else { t }, {n} => if (is_zero(n)) { t } else { t })))
`
    // Non-commuting unary candidate `g : Bit01 -> Bit01` (`id` != `bit_flip`)
    expect(() => run(bitSetup + `
guard(iso_guard(Bool, Bit01, bool_bit_equiv)) my_not : Bool -> Bool := not
my_not := { new := {n} => n; proof := t }
`)).toThrow(/rejected by its guard/)

    // Representation-violating candidate: returns `2` (not in `Bit01`) even though `bit_to_bool(2) = true`
    expect(() => run(bitSetup + `
guard(iso_guard(Bool, Bit01, bool_bit_equiv)) my_not : Bool -> Bool := not
my_not := { new := {n} => if (is_zero(n)) { 2 } else { 0 }; proof := t }
`)).toThrow(/rejected by its guard/)

    // Bogus `Equiv(Bool, Bit01)` (broken left/right inverse)
    expect(() => run(bitSetup + `
bad_equiv := pair({_b} => 0, pair({_n} => true, pair({_b} => t, {_n} => t)))
guard(iso_guard(Bool, Bit01, bad_equiv)) my_not : Bool -> Bool := not
my_not := { new := {n} => if (is_zero(n)) { 1 } else { 0 }; proof := t }
`)).toThrow(/rejected by its guard/)

    // Non-commuting binary candidate in `iso_guard_2` (`bit_or` proposed for `and`)
    expect(() => run(bitSetup + `
guard(iso_guard_2(Bool, Bit01, bool_bit_equiv)) my_and : Bool -> Bool -> Bool := {a, b} => a && b
my_and := { new := {a, b} => if (is_zero(a)) { b } else { 1 }; proof := t }
`)).toThrow(/rejected by its guard/)

    // `iso_guard_io` and `iso_guard_2_io` accept honest mixed-type rewrites and reject non-commuting ones
    expect(() => run(bitSetup + `
id_bool_equiv := pair({b} => b, pair({b} => b, pair({_b} => t, {_b} => t)))
guard(iso_guard_io(Bool, Bit01, bool_bit_equiv, Bool, Bool, id_bool_equiv)) my_id_io : Bool -> Bool := not
my_id_io := { new := {n} => is_zero(n); proof := {b} => if (b) { t } else { t } }
test my_id_io(true) = false
test my_id_io(false) = true

guard(iso_guard_2_io(Bool, Bit01, bool_bit_equiv, Bool, Bool, id_bool_equiv)) my_and_io : Bool -> Bool -> Bool := {a, b} => a && b
my_and_io := { new := {a, b} => if (is_zero(a)) { false } else { not(is_zero(b)) }; proof := {a, b} => if (a) { if (b) { t } else { t } } else { t } }
test my_and_io(true, true) = true
test my_and_io(true, false) = false
`)).not.toThrow()

    expect(() => run(bitSetup + `
id_bool_equiv := pair({b} => b, pair({b} => b, pair({_b} => t, {_b} => t)))
guard(iso_guard_2_io(Bool, Bit01, bool_bit_equiv, Bool, Bool, id_bool_equiv)) my_and_bad : Bool -> Bool -> Bool := {a, b} => a && b
my_and_bad := { new := {_a, _b} => true; proof := t }
`)).toThrow(/rejected by its guard/)
  }, 180000)

  it("open-splice reconciles path_opt_demo.disp and path_opt_demo.opt.disp in BOTH orders", () => {
    const getBinding = (src: string, name: string) => {
      const d = run(src).find(x => x.kind === "Def" && x.name === name)
      if (!d || d.kind !== "Def") throw new Error(`missing ${name}`)
      return d.tree
    }
    const specFlip = getBinding(`open use "path_opt_demo.disp"\n`, "flip_bool")
    const optFlip = getBinding(`open use "path_opt_demo.opt.disp"\n`, "flip_bool")
    expect(session.equal!(specFlip, optFlip)).toBe(false)

    // Order 1: spec then opt -> opt wins
    const order1 = getBinding(`open use "path_opt_demo.disp"\nopen use "path_opt_demo.opt.disp"\n`, "flip_bool")
    expect(session.equal!(order1, optFlip)).toBe(true)

    // Order 2: opt then spec -> opt STILL wins
    const order2 = getBinding(`open use "path_opt_demo.opt.disp"\nopen use "path_opt_demo.disp"\n`, "flip_bool")
    expect(session.equal!(order2, optFlip)).toBe(true)
  }, 180000)
})
