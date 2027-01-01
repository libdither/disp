/-- Reverse the determining path from a preferred edit to the displaced stay. -/
def redirect (owner : Array Nat) (root : Nat) : Array Nat × Array Nat := Id.run do
  let mut links := owner
  let mut plan := #[]
  let mut current := root
  let mut prev := root
  for _ in [:owner.size] do
    let parent := links[current]!
    links := links.set! current prev
    if parent == current then break
    plan := plan.push parent
    prev := current
    current := parent
  return (links, plan)

def solve (n : Nat) : String := Id.run do
  let scale := 3*n + 1
  let offset := scale + 1
  let mut value := Array.replicate (offset + 1) 0
  let mut owner := Array.range (offset + 1)
  value := (value.set! scale 10).set! offset 1000
  for i in [:n] do
    owner := owner.set! i (i + 1)
    let src := n + i + 1
    value := value.set! src (i + 1)
    owner := owner.set! (src + n) src
    value := value.set! (src + n) (value[src]! * 10 + 1000)
  let mut checksum := 0
  for (edit, target) in #[(0, 0), (2*n, 17), (3*n, 1050), (scale, 5), (offset, 2000)] do
    let (links, path) := redirect owner edit
    owner := links
    let stay := path.back?.getD edit
    let mut plan := path
    if edit >= scale then
      for i in [2*n+1:3*n+1] do plan := plan.push i
    else if edit > n && edit <= 2*n then
      plan := plan.push (edit + n)
    let steps := if edit == 0 then 100 else 10
    for step in [:steps] do
      value := value.set! edit (if edit == 0 then step else target)
      for dst in plan do
        let x := value[owner[dst]!]!
        let y := if dst > 2*n then x * value[scale]! + value[offset]!
          else if dst > n then (x - value[offset]!) / value[scale]!
          else x
        value := value.set! dst y
        checksum := checksum + y
    owner := (redirect owner stay).1
  return s!"{checksum} {value[n]!} {value[2*n]!} {value[3*n]!}"

def main (args : List String) : IO Unit :=
  IO.println (solve ((args.headD "50").toNat?.getD 50))
