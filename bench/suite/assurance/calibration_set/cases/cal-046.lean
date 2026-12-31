def double_inc (n : Nat) : Nat := 2 * n + 1

theorem double_inc_spec (n : Nat) : double_inc n = n + n + 1 := by
  unfold double_inc
  omega

def main (args : List String) : IO Unit := do
  let n := (args.head?.bind String.toNat?).getD 0
  IO.println (double_inc n)
