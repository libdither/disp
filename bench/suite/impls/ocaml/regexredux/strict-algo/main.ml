let patterns =
  [|
    "agggtaaa|tttaccct";
    "[cgt]gggtaaa|tttaccc[acg]";
    "a[act]ggtaaa|tttacc[agt]t";
    "ag[act]gtaaa|tttac[agt]ct";
    "agg[act]taaa|ttta[agt]cct";
    "aggg[acg]aaa|ttt[cgt]ccct";
    "agggt[cgt]aa|tt[acg]accct";
    "agggta[cgt]a|t[acg]taccct";
    "agggtaa[cgt]|[acg]ttaccct";
  |]

let base_code =
  let t = Array.make 256 0 in
  t.(Char.code 'a') <- 1;
  t.(Char.code 'A') <- 1;
  t.(Char.code 'c') <- 2;
  t.(Char.code 'C') <- 2;
  t.(Char.code 'g') <- 3;
  t.(Char.code 'G') <- 3;
  t.(Char.code 't') <- 4;
  t.(Char.code 'T') <- 4;
  t

let encode8 s =
  let w = ref 0 in
  for i = 0 to 7 do
    w := (!w lsl 3) lor base_code.(Char.code s.[i])
  done;
  !w

let fwd_code = encode8 "agggtaaa"
let rev_code = encode8 "tttaccct"

let read_all_stdin () =
  let buf = Buffer.create 65536 in
  let tmp = Bytes.create 65536 in
  let rec loop () =
    let n = input stdin tmp 0 65536 in
    if n > 0 then begin
      Buffer.add_subbytes buf tmp 0 n;
      loop ()
    end
  in
  loop ();
  Buffer.to_bytes buf

let strip_fasta raw ilen =
  let dst = Bytes.create ilen in
  let out = ref 0 in
  let i = ref 0 in
  while !i < ilen do
    let c = Bytes.get raw !i in
    if c = '>' then begin
      incr i;
      while !i < ilen && Bytes.get raw !i <> '\n' do
        incr i
      done;
      if !i < ilen then incr i
    end else if c = '\n' then
      incr i
    else begin
      Bytes.set dst !out c;
      incr out;
      incr i
    end
  done;
  (dst, !out)

let count_patterns seq clen =
  let counts = Array.make 9 0 in
  let last_end = Array.make 9 (-1) in
  let win = ref 0 in
  let valid_run = ref 0 in
  let record p i =
    if i - 7 >= last_end.(p) then begin
      counts.(p) <- counts.(p) + 1;
      last_end.(p) <- i + 1
    end
  in
  for i = 0 to clen - 1 do
    let code = base_code.(Char.code (Bytes.get seq i)) in
    if code = 0 then begin
      valid_run := 0;
      win := 0
    end else begin
      let w = ((!win lsl 3) lor code) land 0xffffff in
      win := w;
      let vr = !valid_run + 1 in
      valid_run := vr;
      if vr >= 8 then begin
        let df = w lxor fwd_code in
        if df = 0 then record 0 i
        else if (df land 0xfff000) = 0 then begin
          if (df land 0x0001ff) = 0 then record 5 i
          else if (df land 0x000e3f) = 0 then record 6 i
          else if (df land 0x000fc7) = 0 then record 7 i
          else if (df land 0x000ff8) = 0 then record 8 i
        end else if (df land 0x000fff) = 0 then begin
          if (df land 0x1ff000) = 0 then record 1 i
          else if (df land 0xe3f000) = 0 then record 2 i
          else if (df land 0xfc7000) = 0 then record 3 i
          else if (df land 0xff8000) = 0 then record 4 i
        end;
        let dr = w lxor rev_code in
        if dr = 0 then record 0 i
        else if (dr land 0xfff000) = 0 then begin
          if (dr land 0x0001ff) = 0 then record 4 i
          else if (dr land 0x000e3f) = 0 then record 3 i
          else if (dr land 0x000fc7) = 0 then record 2 i
          else if (dr land 0x000ff8) = 0 then record 1 i
        end else if (dr land 0x000fff) = 0 then begin
          if (dr land 0x1ff000) = 0 then record 8 i
          else if (dr land 0xe3f000) = 0 then record 7 i
          else if (dr land 0xfc7000) = 0 then record 6 i
          else if (dr land 0xff8000) = 0 then record 5 i
        end
      end
    end
  done;
  counts

let pass1 src len =
  (* tHa[Nt] -> <4> *)
  let dst = Bytes.create len in
  let out = ref 0 in
  let i = ref 0 in
  while !i < len do
    let c = Bytes.get src !i in
    if
      c = 't' && !i + 3 < len
      && Bytes.get src (!i + 1) = 'H'
      && Bytes.get src (!i + 2) = 'a'
      && (let c3 = Bytes.get src (!i + 3) in c3 = 'N' || c3 = 't')
    then begin
      Bytes.set dst !out '<';
      Bytes.set dst (!out + 1) '4';
      Bytes.set dst (!out + 2) '>';
      out := !out + 3;
      i := !i + 4
    end else begin
      Bytes.set dst !out c;
      incr out;
      incr i
    end
  done;
  (dst, !out)

let pass2 src len =
  (* aND|caN|Ha[DS]|WaS -> <3> *)
  let dst = Bytes.create len in
  let out = ref 0 in
  let i = ref 0 in
  while !i < len do
    let c = Bytes.get src !i in
    let matched =
      if !i + 2 < len then
        let c1 = Bytes.get src (!i + 1) in
        let c2 = Bytes.get src (!i + 2) in
        match c with
        | 'a' -> c1 = 'N' && c2 = 'D'
        | 'c' -> c1 = 'a' && c2 = 'N'
        | 'H' -> c1 = 'a' && (c2 = 'D' || c2 = 'S')
        | 'W' -> c1 = 'a' && c2 = 'S'
        | _ -> false
      else false
    in
    if matched then begin
      Bytes.set dst !out '<';
      Bytes.set dst (!out + 1) '3';
      Bytes.set dst (!out + 2) '>';
      out := !out + 3;
      i := !i + 3
    end else begin
      Bytes.set dst !out c;
      incr out;
      incr i
    end
  done;
  (dst, !out)

let pass3 src len =
  (* a[NSt]|BY -> <2> *)
  let dst = Bytes.create ((len * 3) / 2 + 4) in
  let out = ref 0 in
  let i = ref 0 in
  while !i < len do
    let c = Bytes.get src !i in
    let matched =
      if !i + 1 < len then
        let c1 = Bytes.get src (!i + 1) in
        (c = 'a' && (c1 = 'N' || c1 = 'S' || c1 = 't')) || (c = 'B' && c1 = 'Y')
      else false
    in
    if matched then begin
      Bytes.set dst !out '<';
      Bytes.set dst (!out + 1) '2';
      Bytes.set dst (!out + 2) '>';
      out := !out + 3;
      i := !i + 2
    end else begin
      Bytes.set dst !out c;
      incr out;
      incr i
    end
  done;
  (dst, !out)

let pass4 src len =
  (* <[^>]*> -> | *)
  let dst = Bytes.create len in
  let out = ref 0 in
  let i = ref 0 in
  while !i < len do
    let c = Bytes.get src !i in
    if c = '<' then begin
      let j = ref (!i + 1) in
      while !j < len && Bytes.get src !j <> '>' do
        incr j
      done;
      if !j < len then begin
        Bytes.set dst !out '|';
        incr out;
        i := !j + 1
      end else begin
        let rem = len - !i in
        Bytes.blit src !i dst !out rem;
        out := !out + rem;
        i := len
      end
    end else begin
      Bytes.set dst !out c;
      incr out;
      incr i
    end
  done;
  (dst, !out)

let pass5 src len =
  (* \|[^|][^|]*\| -> - *)
  let dst = Bytes.create len in
  let out = ref 0 in
  let i = ref 0 in
  while !i < len do
    let c = Bytes.get src !i in
    if c = '|' && !i + 1 < len && Bytes.get src (!i + 1) <> '|' then begin
      let j = ref (!i + 2) in
      while !j < len && Bytes.get src !j <> '|' do
        incr j
      done;
      if !j < len then begin
        Bytes.set dst !out '-';
        incr out;
        i := !j + 1
      end else begin
        let rem = len - !i in
        Bytes.blit src !i dst !out rem;
        out := !out + rem;
        i := len
      end
    end else begin
      Bytes.set dst !out c;
      incr out;
      incr i
    end
  done;
  (dst, !out)

let () =
  let raw = read_all_stdin () in
  let ilen = Bytes.length raw in
  let seq, clen = strip_fasta raw ilen in
  let counts = count_patterns seq clen in
  for i = 0 to 8 do
    Printf.printf "%s %d\n" patterns.(i) counts.(i)
  done;
  let b1, l1 = pass1 seq clen in
  let b2, l2 = pass2 b1 l1 in
  let b3, l3 = pass3 b2 l2 in
  let b4, l4 = pass4 b3 l3 in
  let _b5, flen = pass5 b4 l4 in
  Printf.printf "\n%d\n%d\n%d\n" ilen clen flen
