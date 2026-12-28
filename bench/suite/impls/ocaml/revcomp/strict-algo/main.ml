let comp_table =
  let t = Bytes.init 256 (fun i -> Char.chr i) in
  let pairs =
    [
      ('A', 'T');
      ('B', 'V');
      ('C', 'G');
      ('D', 'H');
      ('G', 'C');
      ('H', 'D');
      ('K', 'M');
      ('M', 'K');
      ('N', 'N');
      ('R', 'Y');
      ('S', 'S');
      ('T', 'A');
      ('U', 'A');
      ('V', 'B');
      ('W', 'W');
      ('Y', 'R');
    ]
  in
  List.iter
    (fun (a, b) ->
      Bytes.set t (Char.code a) b;
      Bytes.set t (Char.code (Char.lowercase_ascii a)) b)
    pairs;
  t

let out_cap = 65536
let out_buf = Bytes.create out_cap
let out_pos = ref 0

let flush_out () =
  if !out_pos > 0 then begin
    output stdout out_buf 0 !out_pos;
    out_pos := 0
  end

let emit_bytes src ofs len =
  if !out_pos + len > out_cap then flush_out ();
  if len > out_cap then output stdout src ofs len
  else begin
    Bytes.blit src ofs out_buf !out_pos len;
    out_pos := !out_pos + len
  end

let emit_revcomp seq slen =
  let i = ref (slen - 1) in
  while !i >= 0 do
    let chunk = if !i + 1 < 60 then !i + 1 else 60 in
    if !out_pos + chunk + 1 > out_cap then flush_out ();
    let base = !out_pos in
    let idx = ref !i in
    for j = 0 to chunk - 1 do
      let c = Bytes.get seq !idx in
      Bytes.set out_buf (base + j) (Bytes.get comp_table (Char.code c));
      decr idx
    done;
    Bytes.set out_buf (base + chunk) '\n';
    out_pos := base + chunk + 1;
    i := !idx
  done

let () =
  let in_buf = Bytes.create 65536 in
  let seq = ref (Bytes.create 65536) in
  let slen = ref 0 in
  let hdr = Buffer.create 128 in
  let in_header = ref false in
  let at_line_start = ref true in
  let has_section = ref false in

  let push_seq c =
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
    Bytes.set s l c;
    slen := l + 1
  in

  let rec read_loop () =
    let n = input stdin in_buf 0 65536 in
    if n > 0 then begin
      for i = 0 to n - 1 do
        let c = Bytes.get in_buf i in
        if !in_header then begin
          Buffer.add_char hdr c;
          if c = '\n' then begin
            let hbytes = Buffer.to_bytes hdr in
            emit_bytes hbytes 0 (Bytes.length hbytes);
            Buffer.clear hdr;
            in_header := false;
            at_line_start := true
          end
        end else if !at_line_start && c = '>' then begin
          if !has_section then begin
            emit_revcomp !seq !slen;
            slen := 0
          end;
          has_section := true;
          in_header := true;
          at_line_start := false;
          Buffer.add_char hdr c
        end else if c = '\n' then
          at_line_start := true
        else if c = '\r' then
          ()
        else begin
          at_line_start := false;
          push_seq c
        end
      done;
      read_loop ()
    end
  in
  read_loop ();
  if Buffer.length hdr > 0 then begin
    let hbytes = Buffer.to_bytes hdr in
    emit_bytes hbytes 0 (Bytes.length hbytes)
  end;
  if !has_section then emit_revcomp !seq !slen;
  flush_out ();
  flush stdout
