def validPair (n j i k a b leftRank rightRank leftEnd rightEnd : Nat) : Bool :=
  decide (j + k ≤ n ∧ i + k ≤ n ∧ leftEnd < rightEnd ∧
    (a < b ∨ (a = b ∧ leftRank < rightRank)))

theorem validPair_sound {n j i k a b u v x y : Nat}
    (h : validPair n j i k a b u v x y = true) :
    k ≤ n - j ∧ k ≤ n - i ∧ x < y ∧ (a < b ∨ (a = b ∧ u < v)) := by
  unfold validPair at h
  have ⟨hj, hi, mismatch, order⟩ := of_decide_eq_true h
  exact ⟨by omega, by omega, mismatch, order⟩

def sortByRank (order rank : Array Nat) (shift classes : Nat) : Array Nat := Id.run do
  let mut counts := Array.replicate (classes + 1) 0
  for i in order do
    let key := rank[i + shift]!
    counts := counts.set! key (counts[key]! + 1)
  let mut start := 0
  for key in [:classes + 1] do
    let size := counts[key]!
    counts := counts.set! key start
    start := start + size
  let mut out := Array.replicate order.size 0
  for i in order do
    let key := rank[i + shift]!
    let pos := counts[key]!
    out := out.set! pos i
    counts := counts.set! key (pos + 1)
  return out

def suffixArray (text : Array Nat) (n : Nat) : Array Nat × Array Nat := Id.run do
  let mut order := Array.range n
  let mut rank := text
  let mut classes := 4
  let mut span := 1
  for _ in [:n] do
    order := sortByRank (sortByRank order rank span classes) rank 0 classes
    let mut next := Array.replicate text.size 0
    classes := 0
    let mut prev := 0
    for i in order do
      if classes == 0 || rank[i]! != rank[prev]! || rank[i + span]! != rank[prev + span]! then
        classes := classes + 1
      next := next.set! i classes
      prev := i
    rank := next
    if classes == n then break
    span := span * 2
  return (order, rank)

def kasai (text sa rank : Array Nat) : Array Nat := Id.run do
  let mut lcp := Array.replicate sa.size 0
  let mut k := 0
  for i in [:sa.size] do
    let r := rank[i]! - 1
    if r == 0 then
      k := 0
    else
      let j := sa[r - 1]!
      for _ in [k:sa.size - max i j] do
        if text[i + k]! != text[j + k]! then break
        k := k + 1
      lcp := lcp.set! r k
      k := k - 1
  return lcp

def solve (n : Nat) : String := Id.run do
  let mut state : UInt32 := 42
  let mut text := Array.replicate (2 * n + 1) 0
  for i in [:n] do
    state := 1664525 * state + 1013904223
    text := text.set! i ((state >>> 30).toNat + 1)
  let (sa, rank) := suffixArray text n
  let lcp := kasai text sa rank
  let mut hashVal := 0
  let mut total := 0
  let mut longest := 0
  for r in [:n] do
    let i := sa[r]!
    let k := lcp[r]!
    if rank[i]! != r + 1 || (r == 0 && k != 0) then return "invalid rank"
    if r > 0 then
      let j := sa[r - 1]!
      if !validPair n j i k text[j]! text[i]! rank[j + 1]! rank[i + 1]! text[j + k]! text[i + k]! then
        return "invalid suffix order or LCP"
    hashVal := (257 * hashVal + i + 1) % 1000000007
    total := total + k
    longest := max longest k
  return s!"{hashVal} {total} {longest}"

def main (args : List String) : IO Unit :=
  IO.println (solve ((args.headD "256").toNat?.getD 256))
