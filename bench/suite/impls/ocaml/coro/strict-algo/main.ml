type stage = {
  prime : int;
  mutable next : stage option;
}

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 100 in
  if n <= 0 then ()
  else begin
    let head = ref None in
    let tail = ref None in
    let found = ref 0 in
    let cand = ref 2 in
    let buf = Buffer.create (n * 6) in
    while !found < n do
      let x = !cand in
      let rec check = function
        | None -> true
        | Some s -> if x mod s.prime = 0 then false else check s.next
      in
      if check !head then begin
        Buffer.add_string buf (string_of_int x);
        Buffer.add_char buf '\n';
        let node = { prime = x; next = None } in
        (match !tail with
         | Some t -> t.next <- Some node
         | None -> head := Some node);
        tail := Some node;
        incr found
      end;
      incr cand
    done;
    output_string stdout (Buffer.contents buf)
  end
