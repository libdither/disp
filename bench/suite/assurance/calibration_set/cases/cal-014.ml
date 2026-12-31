let () =
  let n = int_of_string Sys.argv.(1) in
  let x = ref 1.0 and y = ref 0.0 and vx = ref 0.0 and vy = ref 1.0 in
  let m = 1.0 and dt = 0.01 in
  for _ = 1 to n do
    let d2 = !x *. !x +. !y *. !y in
    let mag = dt /. (d2 *. sqrt d2) in
    let mmag = m *. mag in
    vx := !vx -. !x *. mmag;
    vy := !vy -. !y *. mmag;
    x := !x +. dt *. !vx;
    y := !y +. dt *. !vy
  done;
  let e = 0.5 *. (!vx *. !vx +. !vy *. !vy) -. m /. sqrt (!x *. !x +. !y *. !y) in
  Printf.printf "%.9f\n" e
