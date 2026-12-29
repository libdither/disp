let code_of_char =
  let t = Array.make 256 (-1) in
  t.(Char.code 'A') <- 0;
  t.(Char.code 'a') <- 0;
  t.(Char.code 'C') <- 1;
  t.(Char.code 'c') <- 1;
  t.(Char.code 'G') <- 2;
  t.(Char.code 'g') <- 2;
  t.(Char.code 'T') <- 3;
  t.(Char.code 't') <- 3;
  t

let base_chars = "ACGT"

let read_three_seq () =
  let chunk = Bytes.create 65536 in
  let line_buf = Buffer.create 128 in
  let seq = ref (Bytes.create 65536) in
  let slen = ref 0 in
  let state = ref 0 in
  (* 0 = searching for >THREE, 1 = reading >THREE sequence, 2 = done *)
  let at_line_start = ref true in

  let push_code v =
    let s = !seq in
    let l = !slen in
    let cap = Bytes.length s in
    let s =
      if l >= cap then begin
        let ns = Bytes.create (cap lsl 1) in
        Bytes.blit s 0 ns 0 l;
        seq := ns;
        ns
      end else s
    in
    Bytes.set s l (Char.chr v);
    slen := l + 1
  in

  let rec loop () =
    if !state < 2 then begin
      let n = input stdin chunk 0 65536 in
      if n > 0 then begin
        let i = ref 0 in
        while !i < n && !state < 2 do
          let c = Bytes.get chunk !i in
          if !state = 0 then begin
            if c = '\n' then begin
              let line = Buffer.contents line_buf in
              Buffer.clear line_buf;
              if String.length line >= 6 && String.sub line 0 6 = ">THREE" then begin
                state := 1;
                at_line_start := true
              end
            end else if c <> '\r' then
              Buffer.add_char line_buf c
          end else begin
            if !at_line_start && c = '>' then
              state := 2
            else if c = '\n' then
              at_line_start := true
            else if c <> '\r' then begin
              at_line_start := false;
              let v = code_of_char.(Char.code c) in
              if v >= 0 then push_code v
            end
          end;
          incr i
        done;
        loop ()
      end
    end
  in
  loop ();
  (!seq, !slen)

type ktable = {
  mutable keys : int array;
  mutable vals : int array;
  mutable cap : int;
  mutable mask : int;
  mutable used : int;
}

let table_create init_cap =
  {
    keys = Array.make init_cap (-1);
    vals = Array.make init_cap 0;
    cap = init_cap;
    mask = init_cap - 1;
    used = 0;
  }

let hash_key k mask =
  let h = k lxor (k lsr 17) in
  (h * 0x45d9f3b) land mask

let table_grow tbl =
  let ncap = tbl.cap lsl 1 in
  let nmask = ncap - 1 in
  let nkeys = Array.make ncap (-1) in
  let nvals = Array.make ncap 0 in
  let okeys = tbl.keys and ovals = tbl.vals in
  for i = 0 to tbl.cap - 1 do
    let k = okeys.(i) in
    if k <> -1 then begin
      let slot = ref (hash_key k nmask) in
      while nkeys.(!slot) <> -1 do
        slot := (!slot + 1) land nmask
      done;
      nkeys.(!slot) <- k;
      nvals.(!slot) <- ovals.(i)
    end
  done;
  tbl.keys <- nkeys;
  tbl.vals <- nvals;
  tbl.cap <- ncap;
  tbl.mask <- nmask

let table_incr tbl key =
  if tbl.used * 10 >= tbl.cap * 6 then table_grow tbl;
  let mask = tbl.mask in
  let keys = tbl.keys in
  let slot = ref (hash_key key mask) in
  let found = ref false in
  while not !found do
    let k = keys.(!slot) in
    if k = key then begin
      tbl.vals.(!slot) <- tbl.vals.(!slot) + 1;
      found := true
    end else if k = -1 then begin
      keys.(!slot) <- key;
      tbl.vals.(!slot) <- 1;
      tbl.used <- tbl.used + 1;
      found := true
    end else
      slot := (!slot + 1) land mask
  done

let table_find tbl key =
  let mask = tbl.mask in
  let keys = tbl.keys in
  let slot = ref (hash_key key mask) in
  let rec probe () =
    let k = keys.(!slot) in
    if k = key then tbl.vals.(!slot)
    else if k = -1 then 0
    else begin
      slot := (!slot + 1) land mask;
      probe ()
    end
  in
  probe ()

let count_kmers seq slen k =
  let init_cap = if k <= 4 then 512 else 4096 in
  let tbl = table_create init_cap in
  if slen >= k then begin
    let kmask = (1 lsl (2 * k)) - 1 in
    let key = ref 0 in
    for i = 0 to k - 2 do
      key := (!key lsl 2) lor Char.code (Bytes.get seq i)
    done;
    for i = k - 1 to slen - 1 do
      let nk = ((!key lsl 2) lor Char.code (Bytes.get seq i)) land kmask in
      key := nk;
      table_incr tbl nk
    done
  end;
  tbl

let encode_pattern pat =
  let key = ref 0 in
  for i = 0 to String.length pat - 1 do
    key := (!key lsl 2) lor code_of_char.(Char.code pat.[i])
  done;
  !key

let print_freq entries total =
  let denom = max 1 total in
  Array.sort
    (fun (k1, c1) (k2, c2) ->
      let cmp = compare c2 c1 in
      if cmp <> 0 then cmp else String.compare k1 k2)
    entries;
  for i = 0 to Array.length entries - 1 do
    let k, c = entries.(i) in
    let scaled = (200000 * c + denom) / (2 * denom) in
    Printf.printf "%s %d.%03d\n" k (scaled / 1000) (scaled mod 1000)
  done

let () =
  let seq, slen = read_three_seq () in

  let c1 = Array.make 4 0 in
  for i = 0 to slen - 1 do
    let b = Char.code (Bytes.get seq i) in
    c1.(b) <- c1.(b) + 1
  done;
  let e1 = Array.init 4 (fun i -> (String.make 1 base_chars.[i], c1.(i))) in
  print_freq e1 slen;
  print_char '\n';

  let c2 = Array.make 16 0 in
  for i = 0 to slen - 2 do
    let b0 = Char.code (Bytes.get seq i) in
    let b1 = Char.code (Bytes.get seq (i + 1)) in
    let idx = (b0 lsl 2) lor b1 in
    c2.(idx) <- c2.(idx) + 1
  done;
  let e2 =
    Array.init 16 (fun idx ->
      let s = Bytes.create 2 in
      Bytes.set s 0 base_chars.[idx lsr 2];
      Bytes.set s 1 base_chars.[idx land 3];
      (Bytes.to_string s, c2.(idx)))
  in
  print_freq e2 (slen - 1);
  print_char '\n';

  let targets =
    [|
      "GGT";
      "GGTA";
      "GGTATT";
      "GGTATTTTAATT";
      "GGTATTTTAATTTATAGT";
    |]
  in
  for i = 0 to Array.length targets - 1 do
    let pat = targets.(i) in
    let tbl = count_kmers seq slen (String.length pat) in
    let cnt = table_find tbl (encode_pattern pat) in
    Printf.printf "%d\t%s\n" cnt pat
  done
