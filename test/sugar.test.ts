// Tests for Wave 1 surface syntax sugars, Rust-style operator overloading (`.add`/`.mul`/`.sub`),
// `i++`/`i--` block rebind statements, `== 0`/`== []` fast-paths, rich `match` patterns,
// character literals, `[h, ...t]` spread, `|>` pipe, `!` negation, bare `<-` discards,
// `lib/char.disp`, and Chumsky/Parsec `lib/parser.disp`.
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import { wasmEvalBackend, wasmEvalAvailable, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { eagerBackend } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

function runDispTests(src: string, session: Session<any>): void {
  const decls = parseProgram(src, join(ROOT, "test", "_sugar_test.disp"), { session })
  let ran = 0
  for (const d of decls) {
    if (d.kind === "Test") {
      ran++
      expect(session.equal!(d.lhs, d.rhs), `test at line ${d.line} failed`).toBe(true)
    }
  }
  expect(ran).toBeGreaterThan(0)
}

describe("Wave 1 surface sugars, operator overloading, and rich patterns", () => {
  let session: Session<any>

  beforeAll(() => {
    session = wasmEvalAvailable() ? wasmEvalBackend.createSession() : eagerBackend.createSession()
  })

  afterAll(() => {
    ;(session as WasmEvalSession)?.dispose?.()
  })

  it("Nat.pred, == 0 / == [] fast-paths, +, -, *, <, <=, >, >=, !, ++, |>, i++, i--", () => {
    runDispTests(`
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/nat.disp")}"
open use raw "${join(ROOT, "lib/list.disp")}"
open use raw "${join(ROOT, "lib/record.disp")}"
open use raw "${join(ROOT, "lib/wasm/u64.disp")}"

// 1. Nat.pred and == 0 / == []
test Nat.pred(5) = 4
test 5.pred = 4
test (0 == 0) = true
test (3 == 0) = false
test ([] == []) = true
test ([1] == []) = false
test (!false) = true
test (!true) = false
test (!(3 == 4)) = true

// 2. Arithmetic on Nat (left-assoc -, O(1) +1/-1, Rust-style .add/.mul/.sub)
test (2 + 3) = 5
test (10 - 3 - 2) = 5
test (6 * 7) = 42
test (2 + 3 * 4) = 14
test ((2 + 3) * 4) = 20
test (10 < 20) = true
test (20 < 10) = false
test (10 <= 10) = true
test (10 > 5) = true
test (10 >= 10) = true

// 3. Standalone i++ and i-- block rebind statements
let inc_twice := {n : Nat} => {
	n++
	n++
	n
}
let dec_once := {n : Nat} => {
	n--
	n
}
test inc_twice(5) = 7
test dec_once(5) = 4

// 4. Custom user type with .add and .mul (Rust-style operator overloading!)
raw export Record.new("Vec2", { x : Nat, y : Nat })
raw impl Vec2 {
	add :: {a : Vec2, b : Vec2} -> Vec2 :=> Vec2.new(a.x + b.x, a.y + b.y)
	mul :: {a : Vec2, b : Vec2} -> Vec2 :=> Vec2.new(a.x * b.x, a.y * b.y)
	sub :: {a : Vec2, b : Vec2} -> Vec2 :=> Vec2.new(a.x - b.x, a.y - b.y)
}
let v1 : Vec2 := Vec2.new(3, 4)
let v2 : Vec2 := Vec2.new(10, 2)
let vsum := v1 + v2
let vprod := v1 * v2
let vdiff := v2 - v1
test vsum = Vec2.new(13, 6)
test vprod = Vec2.new(30, 8)
test vdiff = Vec2.new(7, 0)

// 5. U64 operator overloading via U64.add / U64.mul / U64.sub / U64.lt_u
let u1 : U64 := U64.of_nat(10)
let u2 : U64 := U64.of_nat(25)
test (u1 + u2) = U64.of_nat(35)
test (u2 - u1) = U64.of_nat(15)
test (u1 * u2) = U64.of_nat(250)
test (u1 < u2) = true
test (u2 <= u1) = false

// 6. List spread [h, ...t], ++ append, and |> pipe
let xs := [2, 3]
test [1, ...xs] = [1, 2, 3]
test [0, 1, ...xs] = [0, 1, 2, 3]
test ([1, 2] ++ [3, 4]) = [1, 2, 3, 4]
test ("he" ++ "llo") = "hello"
let dbl := {x : Nat} => x * 2
let inc := {x : Nat} => x + 1
test (5 |> dbl |> inc) = 11
`, session)
  })

  it("char literals, lib/char.disp, rich match patterns (0, succ, [], [h, ...t], strings), and bare <- discards", () => {
    runDispTests(`
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/nat.disp")}"
open use raw "${join(ROOT, "lib/list.disp")}"
open use raw "${join(ROOT, "lib/option.disp")}"
open use raw "${join(ROOT, "lib/char.disp")}"
open use raw "${join(ROOT, "lib/parser.disp")}"

// 1. Char literals & lib/char.disp
test 'a' = 97
test '0' = 48
test '\\n' = 10
test Char.is_alpha('z') = true
test Char.is_alpha('A') = true
test Char.is_alpha('_') = true
test Char.is_alpha('5') = false
test Char.is_digit('7') = true
test Char.is_ws('\\t') = true
test Char.to_digit('9') = Some(9)
test Char.from_digit(4) = '4'

// 2. Rich match patterns: 0 / succ(k), [] / [h, ...t], literals
rec fact :: {n : Nat} -> Nat :=>
	match n {
		0 => 1,
		succ(k) => (k + 1) * fact(k),
	}
test fact(5) = 120

rec sum_list :: {xs : List(Nat)} -> Nat :=>
	match xs {
		[] => 0,
		[h, ...tl] => h + sum_list(tl),
	}
test sum_list([10, 20, 12]) = 42

let second_or_0 := {xs} =>
	match xs {
		[_, b, ..._] => b,
		_ => 0,
	}
test second_or_0([1, 99, 3]) = 99
test second_or_0([1]) = 0

let op_code := {s} =>
	match s {
		"Add" => 1,
		"Sub" => 2,
		"Mul" => 3,
		_ => 0,
	}
test op_code("Sub") = 2
test op_code("Other") = 0

// 3. Bare discard statements inside <- blocks + fluent lib/parser.disp combinators
let mk_tok := {k, txt} => ("Tok", [0, k, txt])
let toks := [mk_tok("sym", "("), mk_tok("id", "foo"), mk_tok("sym", ","), mk_tok("id", "bar"), mk_tok("sym", ")")]
let p_pair_ids := {
	sym("(")
	a <- ident
	sym(",")
	b <- ident
	sym(")")
	pure((a, b))
}
test p_pair_ids(toks) = p_ok(("foo", "bar"), [])

let p_delim := ident.sep_until_sym(skip_comma, ")").delimited_by(sym("("), pure(t))
test p_delim(toks) = p_ok(["foo", "bar"], [])
`, session)
  })

  it("unfolds Refine and type aliases on +/-/*/<=/dot, fixes chained + on untyped locals, and errors on non-type +/-/*", () => {
    runDispTests(`
open use raw "${join(ROOT, "lib/surface.disp")}"
open use raw "${join(ROOT, "lib/nat.disp")}"
open use raw "${join(ROOT, "lib/record.disp")}"

let SCALE : Nat := 100
Prob : Type := Refine(Nat, {v} => v <= SCALE)
GeNat := {k} => Refine(Nat, {v} => k <= v)

let f : Nat -> Nat := {x} => x * 2
let weighted : {p : Prob, q : Prob} -> Nat :=> p * f(3) + q * f(4)
test weighted(10, 5) = 100

let weighted_plain : Prob -> Prob -> Nat := {p, q} => p * 3 + q * 4 + 1
test weighted_plain(10, 5) = 51

let dec_prob : {p : Prob} -> Nat :=> p - 1
test dec_prob(10) = 9
test dec_prob(10).pred = 8

let add_ge : {a : GeNat(2), b : GeNat(2)} -> Nat :=> a + b
test add_ge(3, 4) = 7

// Chained '+' on untyped params must stay Nat.add, never fall into Either
let sum3 := {a, b, c} => 1 + a + b + c
test sum3(2, 3, 4) = 10
`, session)

    // Non-type record without .add/.mul must error instead of silently building Either/Pair
    expect(() => runDispTests(`
open use raw "${join(ROOT, "lib/surface.disp")}"
open use raw "${join(ROOT, "lib/nat.disp")}"
open use raw "${join(ROOT, "lib/record.disp")}"
raw export Record.new("TagBox", { id : Nat })
let a : TagBox := TagBox.new(1)
let b : TagBox := TagBox.new(2)
let bad := a + b
test bad = a
`, session)).toThrow(/'\+' operator on 'TagBox'/)

    expect(() => runDispTests(`
open use raw "${join(ROOT, "lib/surface.disp")}"
open use raw "${join(ROOT, "lib/nat.disp")}"
open use raw "${join(ROOT, "lib/record.disp")}"
raw export Record.new("TagBox", { id : Nat })
let a : TagBox := TagBox.new(1)
let b : TagBox := TagBox.new(2)
let bad := a * b
test bad = a
`, session)).toThrow(/'\*' operator on 'TagBox'/)
  })

  it("supports block-level 'let rec' (:= and :=>) and postfix '?' on Option/Result", () => {
    runDispTests(`
open use "${join(ROOT, "lib/surface.disp")}"
open use "${join(ROOT, "lib/nat.disp")}"
open use "${join(ROOT, "lib/option.disp")}"
open use "${join(ROOT, "lib/result.disp")}"
open use raw "${join(ROOT, "lib/record.disp")}"

// 1. Block-level let rec (:= and :=>)
let tri : Nat -> Nat := {n} => {
	let rec go := {k} => if (k == 0) { 0 } else { k + go(k - 1) }
	go(n)
}
test tri(5) = 15

let fact_local : Nat -> Nat := {n} => {
	let rec go : {k : Nat} -> Nat :=> if (k == 0) { 1 } else { k * go(k - 1) }
	go(n)
}
test fact_local(5) = 120

// 2. Postfix '?' on Option (inline, let-bound, chained projection, non-tail if)
let add_opts : Option(Nat) -> Option(Nat) -> Option(Nat) := {a, b} =>
	Some(a? + b?)
test add_opts(Some(3), Some(4)) = Some(7)
test add_opts(None, Some(4)) = None
test add_opts(Some(3), None) = None

let mul_opts : {a : Option(Nat), b : Option(Nat)} -> Option(Nat) :=> {
	let x := a?
	let y := b?
	Some(x * y)
}
test mul_opts(Some(6), Some(7)) = Some(42)
test mul_opts(Some(6), None) = None

raw export Record.new("Pt", { x : Nat, y : Nat })
let get_x : Option(Pt) -> Option(Nat) := {p} => Some(p?.x)
test get_x(Some(Pt.new(9, 2))) = Some(9)
test get_x(None) = None

let cond_try : Bool -> Option(Nat) -> Option(Nat) := {flag, a} => {
	let z := if (flag) { a? } else { 10 }
	Some(z + 1)
}
test cond_try(true, Some(5)) = Some(6)
test cond_try(true, None) = None
test cond_try(false, None) = Some(11)

// 3. Postfix '?' on Result
let add_res : Result(Nat, Nat) -> Result(Nat, Nat) -> Result(Nat, Nat) := {a, b} =>
	Ok(a? + b?)
test add_res(Ok(10), Ok(20)) = Ok(30)
test add_res(Err(99), Ok(20)) = Err(99)
test add_res(Ok(10), Err(77)) = Err(77)

// 4. Nested closure forms its own '?' boundary
let map_inc : Option(Nat) -> Option(Nat) := {o} => {
	let inner : Option(Nat) -> Option(Nat) := {v} => Some(v? + 1)
	inner(o)
}
test map_inc(Some(4)) = Some(5)
test map_inc(None) = None
`, session)

    // '?' on a type without .and_then must throw a clear error
    expect(() => runDispTests(`
open use "${join(ROOT, "lib/surface.disp")}"
open use "${join(ROOT, "lib/nat.disp")}"
open use "${join(ROOT, "lib/option.disp")}"
let bad : Nat -> Option(Nat) := {n} => Some(n?)
test bad(1) = Some(1)
`, session)).toThrow(/'\?' on value of type 'Nat'/)
  })

  it("kernel-checks Refine arithmetic, block let rec induction lemma, and postfix '?' in a checked module", () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-sugar-checked-"))
    try {
      const modPath = join(dir, "checked_mod.disp")
      writeFileSync(modPath, `
open use "${join(ROOT, "lib/surface.disp")}"
open use "${join(ROOT, "lib/nat.disp")}"
open use "${join(ROOT, "lib/option.disp")}"
open use "${join(ROOT, "lib/result.disp")}"

Prob : Type := Refine(Nat, {v} => v <= 100)

weighted : {p : Prob, q : Prob} -> Nat :=> p * 2 + q * 3

add_zero_local : {n : Nat} -> Eq(Nat.add(n, 0), n) :=> {
	let rec go : {k : Nat} -> Eq(Nat.add(k, 0), k) :=>
		if (is_zero(k)) { qed } else { go(nat_pred(k)) }
	go(n)
}

add_opts : Option(Nat) -> Option(Nat) -> Option(Nat) := {a, b} =>
	Some(a? + b?)

add_res : Result(Nat, Nat) -> Result(Nat, Nat) -> Result(Nat, Nat) := {a, b} =>
	Ok(a? + b?)
`)
      runDispTests(`
open use "${join(ROOT, "lib/surface.disp")}"
open use "${join(ROOT, "lib/option.disp")}"
open use "${join(ROOT, "lib/result.disp")}"
open use "${modPath}"
test weighted(10, 5) = 35
test add_opts(Some(3), Some(4)) = Some(7)
test add_opts(None, Some(4)) = None
test add_res(Ok(3), Ok(4)) = Ok(7)
test add_res(Err(1), Ok(4)) = Err(1)
`, session)
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  })
})
