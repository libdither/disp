inductive Tree where
  | leaf
  | node (t : UInt32) (l r : Tree)

def mk : Nat → UInt32 → Tree
  | 0, _ => .leaf
  | d + 1, t => .node t (mk d (t * 2 + 1)) (mk d (t * 2 + 2))

def chk : Tree → UInt64
  | .leaf => 1
  | .node _ l r => 1 + chk l + chk r

def main (args : List String) : IO Unit := do
  let m := max 6 ((args.head? >>= String.toNat?).getD 10)
  IO.println s!"stretch tree of depth {m + 1}\t check: {chk (mk (m + 1) 0)}"
  let ll := mk m 1
  for k in [0:(m - 4) / 2 + 1] do
    let d := 4 + 2 * k
    let it := 1 <<< (m - d + 4)
    let mut s : UInt64 := 0
    for i in [0:it] do s := s + chk (mk d i.toUInt32)
    IO.println s!"{it}\t trees of depth {d}\t check: {s}"
  IO.println s!"long lived tree of depth {m}\t check: {chk ll}"
