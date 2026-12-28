inductive Tree where
  | leaf : Tree
  | node : UInt32 → Tree → Tree → Tree

def makeTree : Nat → UInt32 → Tree
  | 0, _ => .leaf
  | d + 1, tag =>
    let l := makeTree d (tag * 2 + 1)
    let r := makeTree d (tag * 2 + 2)
    .node tag l r

def checkTree : Tree → UInt64
  | .leaf => 1
  | .node _ l r => 1 + checkTree l + checkTree r

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 10
  let minDepth : Nat := 4
  let maxDepth : Nat := if minDepth + 2 > n then minDepth + 2 else n
  let stretchDepth : Nat := maxDepth + 1
  let stretchCheck := checkTree (makeTree stretchDepth 0)
  IO.println s!"stretch tree of depth {stretchDepth}\t check: {stretchCheck}"
  let longLived := makeTree maxDepth 1
  let mut depth := minDepth
  while depth <= maxDepth do
    let iterations : Nat := 1 <<< (maxDepth - depth + minDepth)
    let mut total : UInt64 := 0
    for i in [0:iterations] do
      let t := makeTree depth i.toUInt32
      total := total + checkTree t
    IO.println s!"{iterations}\t trees of depth {depth}\t check: {total}"
    depth := depth + 2
  IO.println s!"long lived tree of depth {maxDepth}\t check: {checkTree longLived}"
