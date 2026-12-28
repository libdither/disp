type tree =
  | Leaf
  | Node of tree * tree

let rec make depth =
  if depth = 0 then Leaf
  else
    let d = depth - 1 in
    Node (make d, make d)

let rec check = function
  | Leaf -> 1
  | Node (l, r) -> 1 + check l + check r

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 10 in
  let min_depth = 4 in
  let max_depth = max (min_depth + 2) n in
  let stretch_depth = max_depth + 1 in
  let stretch_tree = make stretch_depth in
  Printf.printf "stretch tree of depth %d\t check: %d\n" stretch_depth (check stretch_tree);
  let long_lived_tree = make max_depth in
  let rec loop_depths depth =
    if depth <= max_depth then begin
      let iterations = 1 lsl (max_depth - depth + min_depth) in
      let total = ref 0 in
      for _ = 1 to iterations do
        total := !total + check (make depth)
      done;
      Printf.printf "%d\t trees of depth %d\t check: %d\n" iterations depth !total;
      loop_depths (depth + 2)
    end
  in
  loop_depths min_depth;
  Printf.printf "long lived tree of depth %d\t check: %d\n" max_depth (check long_lived_tree)
