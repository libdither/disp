let eval_a i j =
  let ij = i + j in
  1.0 /. float_of_int (((ij * (ij + 1)) lsr 1) + i + 1)

let eval_a_times_u n u au =
  for i = 0 to n - 1 do
    let sum = ref 0.0 in
    for j = 0 to n - 1 do
      sum := !sum +. eval_a i j *. u.(j)
    done;
    au.(i) <- !sum
  done

let eval_at_times_u n u atu =
  for i = 0 to n - 1 do
    let sum = ref 0.0 in
    for j = 0 to n - 1 do
      sum := !sum +. eval_a j i *. u.(j)
    done;
    atu.(i) <- !sum
  done

let eval_ata_times_u n u v tmp =
  eval_a_times_u n u tmp;
  eval_at_times_u n tmp v

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 100 in
  let u = Array.make n 1.0 in
  let v = Array.make n 0.0 in
  let tmp = Array.make n 0.0 in
  for _ = 1 to 10 do
    eval_ata_times_u n u v tmp;
    eval_ata_times_u n v u tmp
  done;
  let vbv = ref 0.0 in
  let vv = ref 0.0 in
  for i = 0 to n - 1 do
    let vi = v.(i) in
    vbv := !vbv +. u.(i) *. vi;
    vv := !vv +. vi *. vi
  done;
  Printf.printf "%.9f\n" (sqrt (!vbv /. !vv))
