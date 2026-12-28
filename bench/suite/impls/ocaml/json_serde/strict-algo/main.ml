type jval =
  | JNull
  | JBool of bool
  | JInt of int64
  | JStr of string
  | JArr of jval array
  | JObj of (string * jval) array

let generate_json n =
  let buf = Buffer.create (max 64 (n * 140)) in
  Buffer.add_string buf "{\"items\":[";
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char buf ',';
    let active = if i land 1 = 0 then "true" else "false" in
    let score = (i * 37 + 11) mod 10000 in
    Buffer.add_string buf "{\"id\":";
    Buffer.add_string buf (string_of_int i);
    Buffer.add_string buf ",\"active\":";
    Buffer.add_string buf active;
    Buffer.add_string buf ",\"name\":\"item_";
    Buffer.add_string buf (string_of_int i);
    Buffer.add_string buf "\",\"tags\":[";
    Buffer.add_string buf (string_of_int (i mod 7));
    Buffer.add_char buf ',';
    Buffer.add_string buf (string_of_int ((i + 1) mod 7));
    Buffer.add_char buf ',';
    Buffer.add_string buf (string_of_int ((i + 2) mod 7));
    Buffer.add_string buf "],\"meta\":{\"score\":";
    Buffer.add_string buf (string_of_int score);
    Buffer.add_string buf ",\"opt\":";
    if i mod 5 = 0 then Buffer.add_string buf "null"
    else Buffer.add_string buf (string_of_int ((i * 17 + 3) mod 1000));
    Buffer.add_string buf "}}"
  done;
  Buffer.add_string buf "],\"count\":";
  Buffer.add_string buf (string_of_int n);
  Buffer.add_char buf '}';
  Buffer.contents buf

type parser = {
  s : string;
  len : int;
  mutable pos : int;
}

let skip_ws p =
  let s = p.s and len = p.len in
  let i = ref p.pos in
  while !i < len && (let c = s.[!i] in c = ' ' || c = '\t' || c = '\n' || c = '\r') do
    incr i
  done;
  p.pos <- !i

let parse_string p =
  if p.pos >= p.len || p.s.[p.pos] <> '"' then failwith "expected '\"'";
  p.pos <- p.pos + 1;
  let start = p.pos in
  let s = p.s and len = p.len in
  let i = ref start in
  let has_escape = ref false in
  while !i < len && s.[!i] <> '"' do
    if s.[!i] = '\\' then begin
      has_escape := true;
      i := !i + 2
    end else
      incr i
  done;
  if !i >= len then failwith "unterminated string";
  if not !has_escape then begin
    let res = String.sub s start (!i - start) in
    p.pos <- !i + 1;
    res
  end else begin
    let buf = Buffer.create (!i - start) in
    let j = ref start in
    while !j < !i do
      let c = s.[!j] in
      if c = '\\' then begin
        incr j;
        if !j >= !i then failwith "bad escape";
        let esc =
          match s.[!j] with
          | '"' -> '"'
          | '\\' -> '\\'
          | '/' -> '/'
          | 'b' -> '\b'
          | 'f' -> '\012'
          | 'n' -> '\n'
          | 'r' -> '\r'
          | 't' -> '\t'
          | other -> other
        in
        Buffer.add_char buf esc;
        incr j
      end else begin
        Buffer.add_char buf c;
        incr j
      end
    done;
    p.pos <- !i + 1;
    Buffer.contents buf
  end

let parse_int p =
  let s = p.s and len = p.len in
  let neg =
    if p.pos < len && s.[p.pos] = '-' then begin
      p.pos <- p.pos + 1;
      true
    end else false
  in
  let start = p.pos in
  let acc = ref 0L in
  let i = ref p.pos in
  while !i < len && s.[!i] >= '0' && s.[!i] <= '9' do
    let d = Char.code s.[!i] - 48 in
    acc := Int64.add (Int64.mul !acc 10L) (Int64.of_int d);
    incr i
  done;
  if !i = start then failwith "expected integer";
  p.pos <- !i;
  if neg then Int64.neg !acc else !acc

let expect_lit p lit =
  let llen = String.length lit in
  if p.pos + llen > p.len then failwith "unexpected eof";
  for i = 0 to llen - 1 do
    if p.s.[p.pos + i] <> lit.[i] then failwith "unexpected literal"
  done;
  p.pos <- p.pos + llen

let rec parse_value p =
  skip_ws p;
  if p.pos >= p.len then failwith "unexpected eof";
  match p.s.[p.pos] with
  | 'n' ->
    expect_lit p "null";
    JNull
  | 't' ->
    expect_lit p "true";
    JBool true
  | 'f' ->
    expect_lit p "false";
    JBool false
  | '"' -> JStr (parse_string p)
  | '[' -> parse_array p
  | '{' -> parse_object p
  | '-' | '0' .. '9' -> JInt (parse_int p)
  | _ -> failwith "unexpected char"

and parse_array p =
  p.pos <- p.pos + 1;
  skip_ws p;
  if p.pos < p.len && p.s.[p.pos] = ']' then begin
    p.pos <- p.pos + 1;
    JArr [||]
  end else begin
    let acc = ref [] in
    let more = ref true in
    while !more do
      let v = parse_value p in
      acc := v :: !acc;
      skip_ws p;
      if p.pos >= p.len then failwith "unterminated array";
      match p.s.[p.pos] with
      | ',' -> p.pos <- p.pos + 1
      | ']' ->
        p.pos <- p.pos + 1;
        more := false
      | _ -> failwith "expected ',' or ']'"
    done;
    JArr (Array.of_list (List.rev !acc))
  end

and parse_object p =
  p.pos <- p.pos + 1;
  skip_ws p;
  if p.pos < p.len && p.s.[p.pos] = '}' then begin
    p.pos <- p.pos + 1;
    JObj [||]
  end else begin
    let acc = ref [] in
    let more = ref true in
    while !more do
      skip_ws p;
      let k = parse_string p in
      skip_ws p;
      if p.pos >= p.len || p.s.[p.pos] <> ':' then failwith "expected ':'";
      p.pos <- p.pos + 1;
      let v = parse_value p in
      acc := (k, v) :: !acc;
      skip_ws p;
      if p.pos >= p.len then failwith "unterminated object";
      match p.s.[p.pos] with
      | ',' -> p.pos <- p.pos + 1
      | '}' ->
        p.pos <- p.pos + 1;
        more := false
      | _ -> failwith "expected ',' or '}'"
    done;
    JObj (Array.of_list (List.rev !acc))
  end

let parse_json s =
  let p = { s; len = String.length s; pos = 0 } in
  let v = parse_value p in
  skip_ws p;
  if p.pos <> p.len then failwith "trailing data";
  v

let walk_ast v =
  let nodes = ref 0 in
  let int_sum = ref 0L in
  let rec go = function
    | JNull | JBool _ | JStr _ -> incr nodes
    | JInt x ->
      incr nodes;
      int_sum := Int64.add !int_sum x
    | JArr arr ->
      incr nodes;
      for i = 0 to Array.length arr - 1 do
        go arr.(i)
      done
    | JObj fields ->
      incr nodes;
      for i = 0 to Array.length fields - 1 do
        go (snd fields.(i))
      done
  in
  go v;
  (!nodes, !int_sum)

let write_escaped_string buf s =
  Buffer.add_char buf '"';
  let len = String.length s in
  let needs_esc = ref false in
  for i = 0 to len - 1 do
    let c = s.[i] in
    if c = '"' || c = '\\' || Char.code c < 32 then needs_esc := true
  done;
  if not !needs_esc then Buffer.add_string buf s
  else
    for i = 0 to len - 1 do
      match s.[i] with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\b' -> Buffer.add_string buf "\\b"
      | '\012' -> Buffer.add_string buf "\\f"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c
    done;
  Buffer.add_char buf '"'

let serialize_json cap v =
  let buf = Buffer.create cap in
  let rec go = function
    | JNull -> Buffer.add_string buf "null"
    | JBool true -> Buffer.add_string buf "true"
    | JBool false -> Buffer.add_string buf "false"
    | JInt x -> Buffer.add_string buf (Int64.to_string x)
    | JStr s -> write_escaped_string buf s
    | JArr arr ->
      Buffer.add_char buf '[';
      for i = 0 to Array.length arr - 1 do
        if i > 0 then Buffer.add_char buf ',';
        go arr.(i)
      done;
      Buffer.add_char buf ']'
    | JObj fields ->
      Buffer.add_char buf '{';
      for i = 0 to Array.length fields - 1 do
        if i > 0 then Buffer.add_char buf ',';
        let k, fv = fields.(i) in
        write_escaped_string buf k;
        Buffer.add_char buf ':';
        go fv
      done;
      Buffer.add_char buf '}'
  in
  go v;
  Buffer.contents buf

let fnv1a_64 s =
  let prime = 1099511628211L in
  let h = ref 0xCBF29CE484222325L in
  let len = String.length s in
  for i = 0 to len - 1 do
    h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code s.[i]))) prime
  done;
  !h

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 50 in
  let s = generate_json n in
  let ast = parse_json s in
  let node_count, int_sum = walk_ast ast in
  let s2 = serialize_json (String.length s) ast in
  if s2 <> s then exit 1;
  let hash = fnv1a_64 s2 in
  Printf.printf "%d %d %Lu %016Lx\n" (String.length s2) node_count int_sum hash
