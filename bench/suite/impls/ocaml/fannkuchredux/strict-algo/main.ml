let fannkuch n =
  let perm1 = Array.init n (fun i -> i) in
  let perm = Array.make n 0 in
  let count = Array.make n 0 in
  let r = ref n in
  let perm_count = ref 0 in
  let checksum = ref 0 in
  let max_flips = ref 0 in
  let finished = ref false in
  while not !finished do
    while !r <> 1 do
      count.(!r - 1) <- !r;
      decr r
    done;
    for i = 0 to n - 1 do
      perm.(i) <- perm1.(i)
    done;
    let flips = ref 0 in
    let k = ref perm.(0) in
    while !k <> 0 do
      let kv = !k in
      let half = (kv + 1) lsr 1 in
      for i = 0 to half - 1 do
        let j = kv - i in
        let tmp = perm.(i) in
        perm.(i) <- perm.(j);
        perm.(j) <- tmp
      done;
      incr flips;
      k := perm.(0)
    done;
    let f = !flips in
    if f > !max_flips then max_flips := f;
    if (!perm_count land 1) = 0 then checksum := !checksum + f
    else checksum := !checksum - f;
    let advancing = ref true in
    while !advancing do
      if !r = n then begin
        finished := true;
        advancing := false
      end else begin
        let p0 = perm1.(0) in
        let rv = !r in
        for i = 0 to rv - 1 do
          perm1.(i) <- perm1.(i + 1)
        done;
        perm1.(rv) <- p0;
        let c = count.(rv) - 1 in
        count.(rv) <- c;
        if c > 0 then advancing := false
        else incr r
      end
    done;
    incr perm_count
  done;
  (!checksum, !max_flips)

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 7 in
  let checksum, max_flips = fannkuch n in
  Printf.printf "%d\nPfannkuchen(%d) = %d\n" checksum n max_flips
