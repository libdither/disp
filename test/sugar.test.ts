// Tests for Wave 1 surface syntax sugars, Rust-style operator overloading (`.add`/`.mul`/`.sub`),
// `i++`/`i--` block rebind statements, `== 0`/`== []` fast-paths, rich `match` patterns,
// character literals, `[h, ...t]` spread, `|>` pipe, `!` negation, bare `<-` discards,
// `lib/char.disp`, and Chumsky/Parsec `lib/parser.disp`.
import { describe, it, expect, beforeAll, afterAll } from "vitest"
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
})
