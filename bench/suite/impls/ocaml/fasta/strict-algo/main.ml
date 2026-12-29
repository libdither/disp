let line_width = 60

let alu =
  "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGA"
  ^ "TCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACT"
  ^ "AAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAG"
  ^ "GCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCG"
  ^ "CCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"

let iub =
  [|
    ('a', 0.27);
    ('c', 0.12);
    ('g', 0.12);
    ('t', 0.27);
    ('B', 0.02);
    ('D', 0.02);
    ('H', 0.02);
    ('K', 0.02);
    ('M', 0.02);
    ('N', 0.02);
    ('R', 0.02);
    ('S', 0.02);
    ('V', 0.02);
    ('W', 0.02);
    ('Y', 0.02);
  |]

let homosapiens =
  [|
    ('a', 0.3029549426680);
    ('c', 0.1979883004921);
    ('g', 0.1975473066391);
    ('t', 0.3015094502008);
  |]

let seed = ref 42

let next_random () =
  let s = (!seed * 3877 + 29573) mod 139968 in
  seed := s;
  float_of_int s /. 139968.0

let make_cumulative table =
  let len = Array.length table in
  let chars = Bytes.create len in
  let probs = Array.make len 0.0 in
  let cp = ref 0.0 in
  for i = 0 to len - 1 do
    let c, p = table.(i) in
    cp := !cp +. p;
    Bytes.set chars i c;
    probs.(i) <- !cp
  done;
  (chars, probs)

let out_cap = 65536
let out_buf = Bytes.create out_cap
let out_pos = ref 0

let flush_buf () =
  if !out_pos > 0 then begin
    output stdout out_buf 0 !out_pos;
    out_pos := 0
  end

let emit_string s =
  let len = String.length s in
  if !out_pos + len > out_cap then flush_buf ();
  if len > out_cap then output_string stdout s
  else begin
    Bytes.blit_string s 0 out_buf !out_pos len;
    out_pos := !out_pos + len
  end

let repeat_fasta header src count =
  emit_string header;
  let slen = String.length src in
  let dbl = src ^ src in
  let rem = ref count in
  let pos = ref 0 in
  while !rem > 0 do
    let chunk = if !rem < line_width then !rem else line_width in
    if !out_pos + chunk + 1 > out_cap then flush_buf ();
    Bytes.blit_string dbl !pos out_buf !out_pos chunk;
    Bytes.set out_buf (!out_pos + chunk) '\n';
    out_pos := !out_pos + chunk + 1;
    let next_pos = !pos + chunk in
    pos := if next_pos >= slen then next_pos - slen else next_pos;
    rem := !rem - chunk
  done

let random_fasta header table count =
  emit_string header;
  let chars, probs = make_cumulative table in
  let last = Array.length probs - 1 in
  let rem = ref count in
  while !rem > 0 do
    let chunk = if !rem < line_width then !rem else line_width in
    if !out_pos + chunk + 1 > out_cap then flush_buf ();
    let base = !out_pos in
    for j = 0 to chunk - 1 do
      let r = next_random () in
      let i = ref 0 in
      while !i < last && r >= probs.(!i) do
        incr i
      done;
      Bytes.set out_buf (base + j) (Bytes.get chars !i)
    done;
    Bytes.set out_buf (base + chunk) '\n';
    out_pos := base + chunk + 1;
    rem := !rem - chunk
  done

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 1000 in
  repeat_fasta ">ONE Homo sapiens alu\n" alu (2 * n);
  random_fasta ">TWO IUB ambiguity codes\n" iub (3 * n);
  random_fasta ">THREE Homo sapiens frequency\n" homosapiens (5 * n);
  flush_buf ();
  flush stdout
