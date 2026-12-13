import assert from 'node:assert/strict'
import { describe, it } from 'node:test'
import { computeTypeInlays, type TypeInlay } from '../src/lib/editor/inlays.ts'

function renderWithInlays(src: string, inlays: TypeInlay[]): string {
  let out = ''
  let last = 0
  for (const h of inlays) {
    out += src.slice(last, h.pos) + `«${h.text}»`
    last = h.pos
  }
  out += src.slice(last)
  return out
}

const DAY3_SOURCE = `open use "../std.disp"

// 1: forward map  (A + B -> C) -> (A -> C) * (B -> C)
puzzle : [A, B, C] -> {f : (A + B) -> C} -> (A -> C) * (B -> C) :=>
  ({a} => f(Left(a)), {b} => f(Right(b)))

// 2: inverse map  (A -> C) * (B -> C) -> (A + B -> C)
unpuzzle : [A, B, C] -> {p : (A -> C) * (B -> C)} -> (A + B) -> C :=>
  {e} => match e { Left(a) => p.fst(a), Right(b) => p.snd(b) }

// 3: both round-trips equal the identity (funext & pair eta built into <->)
left_inv : [A, B, C] -> {f : (A + B) -> C} -> unpuzzle(puzzle(f)) <-> f :=>
  {e} => match e { Left(_a) => t, Right(_b) => t }

right_inv : [A, B, C] -> {p : (A -> C) * (B -> C)} -> puzzle(unpuzzle(p)) <-> p :=> t

// 4: exponent law C^(A + B) = C^A * C^B (universal property of coproducts), via univalence
exp_sum : {A, B, C : Type} -> ((A + B) -> C) <-> ((A -> C) * (B -> C)) :=>
  (puzzle, unpuzzle, left_inv, right_inv)`

const DAY2_SOURCE = `open use "lib/std.disp"

// 1, 2: puzzle1 and puzzle3 can be defined directly
puzzle1 : [A] -> {a : A} -> Not(Not(A)) :=> {k} => k(a)
puzzle3 : [A] -> {f : Not(Not(Not(A)))} -> Not(A) :=> {a} => f(puzzle1(a))

// 3: double negation elimination (Puzzle2) can't be defined constructively —
// implementing it would decide "A or not A" (LEM) for every type
Puzzle2 : Type_1 := {A : Type} -> Not(Not(A)) -> A
puzzle2_implies_lem : {A : Type, p2 : Puzzle2} -> A + Not(A) :=> p2(A + Not(A), {k} => k(Right({a} => k(Left(a)))))

// 4: we can define it in a classical context, where LEM is a tracked effect
// EffectFn passes a tracked effect handler (in -> out) and returns ret
Classical : {A, R : Type} -> Type :=>
  EffectFn{ tag := "Classical", in := Unit, out := A + Not(A), ret := R }

puzzle2 : [A] -> {nn : Not(Not(A))} -> Classical(A, A) :=> {decide} =>
  match decide(t) { Left(a) => a, Right(na) => nn(na) }

// types are predicates: PureType_0 (effect-free universe) rejects Classical
pure_forbids_classical : {A : Type} ->
  PureType_0(Classical(A, A)) <-> false :=> Path.refl(Bool, false)`

describe('computeTypeInlays', () => {
  it('infers all expected hints on Day 3 (exp_sum)', () => {
    const inlays = computeTypeInlays(DAY3_SOURCE)
    assert.notEqual(inlays, null)
    const rendered = renderWithInlays(DAY3_SOURCE, inlays!)
    assert.ok((rendered).includes('[A, B, C«: Type»] -> {f : (A + B) -> C}'))
    assert.ok((rendered).includes('({a«: A»} => f(Left(a)), {b«: B»} => f(Right(b)))'))
    assert.ok((rendered).includes('{e«: A + B»} => match e { Left(a«: A») => p.fst(a), Right(b«: B») => p.snd(b) }'))
    assert.ok((rendered).includes('left_inv : [A, B, C«: Type»] -> {f : (A + B) -> C} -> unpuzzle(puzzle(f)) <-> f :=>\n  {e«: A + B»} => match e { Left(_a) => t, Right(_b) => t }'))
    assert.ok((rendered).includes('right_inv : [A, B, C«: Type»] ->'))
    // Already annotated `{A, B, C : Type}` must not receive duplicate hints
    assert.ok((rendered).includes('exp_sum : {A, B, C : Type} ->'))
  })

  it('infers all expected hints on Day 2 (Classical / Not / EffectFn)', () => {
    const inlays = computeTypeInlays(DAY2_SOURCE)
    assert.notEqual(inlays, null)
    const rendered = renderWithInlays(DAY2_SOURCE, inlays!)
    assert.ok((rendered).includes('puzzle1 : [A«: Type»] -> {a : A} -> Not(Not(A)) :=> {k«: Not(A)»} => k(a)'))
    assert.ok((rendered).includes('puzzle3 : [A«: Type»] -> {f : Not(Not(Not(A)))} -> Not(A) :=> {a«: A»} => f(puzzle1(a))'))
    assert.ok((rendered).includes('p2(A + Not(A), {k«: Not(A + Not(A))»} => k(Right({a«: A»} => k(Left(a)))))'))
    assert.ok((rendered).includes('puzzle2 : [A«: Type»] -> {nn : Not(Not(A))} -> Classical(A, A) :=> {decide«: Unit -> A + Not(A)»} =>'))
    assert.ok((rendered).includes('match decide(t) { Left(a«: A») => a, Right(na«: Not(A)») => nn(na) }'))
  })

  it('handles Option, Result, user data types, and explicit annotations without duplicates', () => {
    const src = `open use "../std.disp"

data Box(A : Type) := Wrap(val : A) | EmptyBox

unbox : [A] -> {b : Box(A), fallback : A} -> A :=>
  match b { Wrap(x) => x, EmptyBox => fallback }

opt_map : [A, B] -> {f : A -> B, o : Option(A)} -> Option(B) :=>
  match o { Some(x) => Some(f(x)), None => None }

typed_lam : (Nat -> Nat) := {n : Nat} => n`

    const inlays = computeTypeInlays(src)
    assert.notEqual(inlays, null)
    const rendered = renderWithInlays(src, inlays!)
    assert.ok((rendered).includes('match b { Wrap(x«: A») => x, EmptyBox => fallback }'))
    assert.ok((rendered).includes('match o { Some(x«: A») => Some(f(x)), None => None }'))
    assert.ok((rendered).includes('typed_lam : (Nat -> Nat) := {n : Nat} => n'))
  })

  it('handles recursive functions and unannotated let bindings cleanly', () => {
    const src = `open use "../std.disp"

rec id_nat : {n : Nat} -> Nat :=> n

answer := id_nat(42)

apply_twice : {f : Nat -> Nat} -> Nat -> Nat :=> {x} => {
  let y := f(x)
  f(y)
}`
    const inlays = computeTypeInlays(src)
    assert.notEqual(inlays, null)
    const rendered = renderWithInlays(src, inlays!)
    assert.ok((rendered).includes('answer«: Nat» := id_nat(42)'))
    assert.ok((rendered).includes('{x«: Nat»} =>'))
    assert.ok((rendered).includes('let y«: Nat» := f(x)'))
  })

  it('returns null on syntax errors instead of throwing', () => {
    assert.equal(computeTypeInlays('foo : [A -> {x =>'), null)
  })
})
