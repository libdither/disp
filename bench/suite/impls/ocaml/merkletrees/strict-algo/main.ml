type node =
  | Leaf of int64
  | Internal of int64 * node * node

let mix64 x =
  let x = Int64.mul (Int64.logxor x (Int64.shift_right_logical x 30)) 0xBF58476D1CE4E5B9L in
  let x = Int64.mul (Int64.logxor x (Int64.shift_right_logical x 27)) 0x94D049BB133111EBL in
  Int64.logxor x (Int64.shift_right_logical x 31)

let node_hash lh rh =
  let rot = Int64.logor (Int64.shift_left rh 17) (Int64.shift_right_logical rh 47) in
  mix64 (Int64.logxor (Int64.logxor lh rot) 0xD1B54A32D192ED03L)

let hash_of = function
  | Leaf h -> h
  | Internal (h, _, _) -> h

let rec build depth idx =
  if depth = 0 then
    Leaf (mix64 (Int64.logxor idx 0x9E3779B97F4A7C15L))
  else
    let next_idx = Int64.shift_left idx 1 in
    let left = build (depth - 1) next_idx in
    let right = build (depth - 1) (Int64.logor next_idx 1L) in
    Internal (node_hash (hash_of left) (hash_of right), left, right)

let rec verify = function
  | Leaf _ -> 1
  | Internal (h, left, right) ->
    if h <> node_hash (hash_of left) (hash_of right) then 0
    else
      let lc = verify left in
      if lc = 0 then 0
      else
        let rc = verify right in
        if rc = 0 then 0
        else 1 + lc + rc

let () =
  let depth = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 10 in
  let root = build depth 0L in
  let verified = verify root in
  Printf.printf "%016Lx %d\n" (hash_of root) verified
