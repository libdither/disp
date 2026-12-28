let cap = 256
let key_space = 512

let fnv_prime = 1099511628211L
let lcg_mul = 6364136223846793005L
let lcg_add = 1442695040888963407L

let run n =
  let key_to_node = Array.make key_space (-1) in
  let keys = Array.make cap 0 in
  let vals = Array.make cap 0 in
  let prev = Array.make cap (-1) in
  let next = Array.make cap (-1) in
  let head = ref (-1) in
  let tail = ref (-1) in
  let size = ref 0 in
  let hits = ref 0 in
  let misses = ref 0 in
  let evictions = ref 0 in
  let state = ref 0x123456789ABCDEF0L in
  let checksum = ref 0xCBF29CE484222325L in

  let move_to_front idx =
    let h = !head in
    if idx <> h then begin
      let p = prev.(idx) in
      let nx = next.(idx) in
      if p <> -1 then next.(p) <- nx;
      if nx <> -1 then prev.(nx) <- p else tail := p;
      prev.(idx) <- -1;
      next.(idx) <- h;
      if h <> -1 then prev.(h) <- idx else tail := idx;
      head := idx
    end
  in

  for step = 0 to n - 1 do
    let s = Int64.add (Int64.mul !state lcg_mul) lcg_add in
    state := s;
    let hi32 = Int64.to_int (Int64.shift_right_logical s 32) in
    let op = hi32 mod 10 in
    let key = (Int64.to_int (Int64.shift_right_logical s 16)) land 511 in
    if op < 6 then begin
      let idx = key_to_node.(key) in
      if idx <> -1 then begin
        move_to_front idx;
        incr hits;
        checksum := Int64.mul (Int64.logxor !checksum (Int64.of_int vals.(idx))) fnv_prime
      end else begin
        incr misses;
        checksum := Int64.mul (Int64.logxor !checksum (Int64.of_int (key + 1))) fnv_prime
      end
    end else begin
      let v =
        Int64.to_int
          (Int64.logand
             (Int64.logxor (Int64.shift_right_logical s 8) (Int64.of_int step))
             0xFFFFFFFFL)
      in
      let idx = key_to_node.(key) in
      if idx <> -1 then begin
        vals.(idx) <- v;
        move_to_front idx
      end else if !size < cap then begin
        let nidx = !size in
        incr size;
        keys.(nidx) <- key;
        vals.(nidx) <- v;
        key_to_node.(key) <- nidx;
        let h = !head in
        prev.(nidx) <- -1;
        next.(nidx) <- h;
        if h <> -1 then prev.(h) <- nidx else tail := nidx;
        head := nidx
      end else begin
        incr evictions;
        let tidx = !tail in
        key_to_node.(keys.(tidx)) <- -1;
        keys.(tidx) <- key;
        vals.(tidx) <- v;
        key_to_node.(key) <- tidx;
        move_to_front tidx
      end
    end
  done;

  let cur = ref !head in
  while !cur <> -1 do
    let idx = !cur in
    let kv =
      Int64.logor
        (Int64.shift_left (Int64.of_int keys.(idx)) 32)
        (Int64.of_int vals.(idx))
    in
    checksum := Int64.mul (Int64.logxor !checksum kv) fnv_prime;
    cur := next.(idx)
  done;

  Printf.printf "%d %d %d %d %016Lx\n" !hits !misses !evictions !size !checksum

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 2000 in
  run n
