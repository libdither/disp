let mandelbrot n =
  set_binary_mode_out stdout true;
  let header = Printf.sprintf "P4\n%d %d\n" n n in
  output_string stdout header;
  let row_bytes = (n + 7) lsr 3 in
  let row = Bytes.create row_bytes in
  let inv_n = 2.0 /. float_of_int n in
  let rec iter cr ci zr zi k =
    let tr = zr *. zr in
    let ti = zi *. zi in
    if tr +. ti > 4.0 then 0
    else if k = 0 then 1
    else iter cr ci (tr -. ti +. cr) ((zr +. zr) *. zi +. ci) (k - 1)
  in
  for y = 0 to n - 1 do
    let ci = float_of_int y *. inv_n -. 1.0 in
    let byte_acc = ref 0 in
    let bit_num = ref 0 in
    let col = ref 0 in
    for x = 0 to n - 1 do
      let cr = float_of_int x *. inv_n -. 1.5 in
      let bit = iter cr ci cr ci 49 in
      byte_acc := (!byte_acc lsl 1) lor bit;
      incr bit_num;
      if !bit_num = 8 then begin
        Bytes.set row !col (Char.chr !byte_acc);
        incr col;
        byte_acc := 0;
        bit_num := 0
      end
    done;
    if !bit_num > 0 then begin
      Bytes.set row !col (Char.chr (!byte_acc lsl (8 - !bit_num)))
    end;
    output stdout row 0 row_bytes
  done;
  flush stdout

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 200 in
  mandelbrot n
