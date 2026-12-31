inductive Tree where
  | leaf : Tree
  | node : UInt32 → Tree → Tree → Tree
  deriving Inhabited

partial def makeTree (d tag : UInt32) : Tree :=
  if d == 0 then .leaf
  else
    let d1 := d - 1
    let t2 := tag * 2
    .node tag (makeTree d1 (t2 + 1)) (makeTree d1 (t2 + 2))

def checkTree : Tree → UInt64
  | .leaf => 1
  | .node _ l r => 1 + checkTree l + checkTree r

private def sumRange (depth : UInt32) (lo hi : Nat) : UInt64 := Id.run do
  let mut acc : UInt64 := 0
  for i in [lo:hi] do
    acc := acc + checkTree (makeTree depth i.toUInt32)
  return acc

private def runDepth (depth iters : Nat) : Task UInt64 :=
  let d32 := depth.toUInt32
  if iters >= 128 then Id.run do
    let parts := 4
    let mut subs : Array (Task UInt64) := Array.mkEmpty parts
    for p in [0:parts] do
      let lo := (iters * p) / parts
      let hi := (iters * (p + 1)) / parts
      subs := subs.push (Task.spawn fun _ => sumRange d32 lo hi)
    return Task.spawn fun _ => Id.run do
      let mut total : UInt64 := 0
      for s in subs do total := total + s.get
      return total
  else
    Task.spawn fun _ => sumRange d32 0 iters

def main (args : List String) : IO Unit := do
  let n := (args.head? >>= String.toNat?).getD 10
  let maxDepth := max 6 n
  let stretchDepth := maxDepth + 1
  let stretchTask := Task.spawn fun _ => checkTree (makeTree stretchDepth.toUInt32 0)
  let longLivedTask := Task.spawn fun _ => makeTree maxDepth.toUInt32 1
  let numDepths := (maxDepth - 4) / 2 + 1
  let mut tasks : Array (Nat × Nat × Task UInt64) := Array.mkEmpty numDepths
  for k in [0:numDepths] do
    let d := 4 + 2 * k
    let iters := 1 <<< (maxDepth - d + 4)
    tasks := tasks.push (iters, d, runDepth d iters)
  IO.println s!"stretch tree of depth {stretchDepth}\t check: {stretchTask.get}"
  for (iters, d, tk) in tasks do
    IO.println s!"{iters}\t trees of depth {d}\t check: {tk.get}"
  IO.println s!"long lived tree of depth {maxDepth}\t check: {checkTree longLivedTask.get}"
