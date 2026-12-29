structure Stage where
  prime : UInt32
  next  : Nat
  deriving Inhabited

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 100
  if n == 0 then return
  let mut stages : Array Stage := Array.mkEmpty (n + 1)
  stages := stages.push { prime := 0, next := 0 }
  let mut head : Nat := 0
  let mut tail : Nat := 0
  let mut found : Nat := 0
  let mut cand : UInt32 := 2
  let mut out : Array String := Array.mkEmpty n
  while found < n do
    let mut passed := true
    let mut cur := head
    while cur != 0 do
      let s := stages[cur]!
      if cand % s.prime == 0 then
        passed := false
        break
      cur := s.next
    if passed then
      out := out.push (toString cand)
      let id := stages.size
      stages := stages.push { prime := cand, next := 0 }
      if tail != 0 then
        let prev := stages[tail]!
        stages := stages.set! tail { prev with next := id }
      else
        head := id
      tail := id
      found := found + 1
    cand := cand + 1
  IO.print (String.intercalate "\n" out.toList ++ "\n")
