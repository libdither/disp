def greetingTarget : String :=
  "world"

def formatGreeting (target : String) : String :=
  "Hello " ++ target ++ "!\n"

def expectedAsciiCodes : List Nat :=
  [72, 101, 108, 108, 111, 32, 119, 111, 114, 108, 100, 33, 10]

theorem formatGreeting_spec (target : String) :
    formatGreeting target = "Hello " ++ target ++ "!\n" :=
  rfl

theorem formatGreeting_world :
    formatGreeting greetingTarget = "Hello world!\n" :=
  rfl

theorem greeting_ascii_codes :
    (formatGreeting greetingTarget).toList.map Char.toNat = expectedAsciiCodes := by
  decide

theorem greeting_length :
    (formatGreeting greetingTarget).length = 13 := by
  decide

theorem greeting_trailing_lf :
    (formatGreeting greetingTarget).toList.getLast? = some '\n' := by
  decide

theorem formatGreeting_length (target : String) :
    (formatGreeting target).toList.length = target.toList.length + 8 := by
  unfold formatGreeting
  simp [String.toList_append]

def main (_ : List String) : IO Unit := do
  let out ← IO.getStdout
  out.putStr (formatGreeting greetingTarget)
