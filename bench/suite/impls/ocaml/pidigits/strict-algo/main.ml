let base_bits = 30
let base = 1 lsl base_bits
let base_mask = base - 1
let base_f = float_of_int base

type nat = {
  mutable d : int array;
  mutable len : int;
}

type bigint = {
  mutable neg : bool;
  mag : nat;
}

let nat_make cap = { d = Array.make (max 4 cap) 0; len = 0 }

let nat_of_int v =
  let a = nat_make 4 in
  if v > 0 then begin
    a.d.(0) <- v;
    a.len <- 1
  end;
  a

let nat_ensure a need =
  let cur = Array.length a.d in
  if cur < need then begin
    let ncap = max need (cur lsl 1) in
    let nd = Array.make ncap 0 in
    Array.blit a.d 0 nd 0 a.len;
    a.d <- nd
  end

let nat_trim a =
  let l = ref a.len in
  let d = a.d in
  while !l > 0 && d.(!l - 1) = 0 do
    decr l
  done;
  a.len <- !l

let nat_copy dst src =
  let l = src.len in
  nat_ensure dst l;
  if l > 0 then Array.blit src.d 0 dst.d 0 l;
  dst.len <- l

let nat_cmp a b =
  if a.len <> b.len then compare a.len b.len
  else
    let ad = a.d and bd = b.d in
    let i = ref (a.len - 1) in
    let res = ref 0 in
    while !i >= 0 && !res = 0 do
      let va = ad.(!i) and vb = bd.(!i) in
      if va <> vb then res := if va < vb then -1 else 1;
      decr i
    done;
    !res

let nat_mul_small a m =
  if m = 0 || a.len = 0 then a.len <- 0
  else if m <> 1 then begin
    let l = a.len in
    nat_ensure a (l + 2);
    let d = a.d in
    let carry = ref 0 in
    for i = 0 to l - 1 do
      let v = d.(i) * m + !carry in
      d.(i) <- v land base_mask;
      carry := v lsr base_bits
    done;
    let idx = ref l in
    while !carry > 0 do
      nat_ensure a (!idx + 1);
      a.d.(!idx) <- !carry land base_mask;
      carry := !carry lsr base_bits;
      incr idx
    done;
    a.len <- !idx
  end

let nat_add_to dst src =
  let sl = src.len in
  if sl > 0 then begin
    let dl = dst.len in
    let ml = max dl sl in
    nat_ensure dst (ml + 1);
    let dd = dst.d and sd = src.d in
    let carry = ref 0 in
    for i = 0 to ml - 1 do
      let a = if i < dl then dd.(i) else 0 in
      let b = if i < sl then sd.(i) else 0 in
      let v = a + b + !carry in
      if v >= base then begin
        dd.(i) <- v - base;
        carry := 1
      end else begin
        dd.(i) <- v;
        carry := 0
      end
    done;
    if !carry > 0 then begin
      dd.(ml) <- !carry;
      dst.len <- ml + 1
    end else dst.len <- ml
  end

let nat_add_mul_small dst src m =
  let sl = src.len in
  if sl > 0 && m > 0 then begin
    let dl = dst.len in
    let ml = max dl sl in
    nat_ensure dst (ml + 2);
    let dd = dst.d and sd = src.d in
    let carry = ref 0 in
    for i = 0 to ml - 1 do
      let a = if i < dl then dd.(i) else 0 in
      let b = if i < sl then sd.(i) * m else 0 in
      let v = a + b + !carry in
      dd.(i) <- v land base_mask;
      carry := v lsr base_bits
    done;
    let idx = ref ml in
    while !carry > 0 do
      nat_ensure dst (!idx + 1);
      dst.d.(!idx) <- !carry land base_mask;
      carry := !carry lsr base_bits;
      incr idx
    done;
    dst.len <- !idx
  end

let nat_sub_from_bigger a b =
  let al = a.len and bl = b.len in
  let ad = a.d and bd = b.d in
  let borrow = ref 0 in
  for i = 0 to al - 1 do
    let vb = if i < bl then bd.(i) else 0 in
    let v = ad.(i) - vb - !borrow in
    if v < 0 then begin
      ad.(i) <- v + base;
      borrow := 1
    end else begin
      ad.(i) <- v;
      borrow := 0
    end
  done;
  nat_trim a

let nat_sub_rev a b =
  let al = a.len and bl = b.len in
  nat_ensure a bl;
  let ad = a.d and bd = b.d in
  let borrow = ref 0 in
  for i = 0 to bl - 1 do
    let va = if i < al then ad.(i) else 0 in
    let v = bd.(i) - va - !borrow in
    if v < 0 then begin
      ad.(i) <- v + base;
      borrow := 1
    end else begin
      ad.(i) <- v;
      borrow := 0
    end
  done;
  a.len <- bl;
  nat_trim a

let nat_divmod_small a b tmp_prod =
  if nat_cmp a b < 0 then 0
  else begin
    let bn = b.len in
    let get x i = if i >= 0 && i < x.len then x.d.(i) else 0 in
    let b_f =
      float_of_int b.d.(bn - 1) *. base_f
      +. float_of_int (get b (bn - 2))
    in
    let a_f =
      float_of_int (get a bn) *. (base_f *. base_f)
      +. float_of_int (get a (bn - 1)) *. base_f
      +. float_of_int (get a (bn - 2))
    in
    let q = ref (int_of_float (a_f /. b_f)) in
    nat_copy tmp_prod b;
    nat_mul_small tmp_prod !q;
    while nat_cmp tmp_prod a > 0 do
      decr q;
      nat_sub_from_bigger tmp_prod b
    done;
    nat_sub_from_bigger a tmp_prod;
    while nat_cmp a b >= 0 do
      incr q;
      nat_sub_from_bigger a b
    done;
    !q
  end

let acc_add_nat_mul acc src m tmp =
  nat_copy tmp src;
  nat_mul_small tmp m;
  if not acc.neg then nat_add_to acc.mag tmp
  else
    let c = nat_cmp acc.mag tmp in
    if c > 0 then nat_sub_from_bigger acc.mag tmp
    else if c = 0 then begin
      acc.mag.len <- 0;
      acc.neg <- false
    end else begin
      nat_sub_rev acc.mag tmp;
      acc.neg <- false
    end

let acc_sub_nat_mul acc src m tmp =
  if m > 0 then begin
    nat_copy tmp src;
    nat_mul_small tmp m;
    if acc.neg then nat_add_to acc.mag tmp
    else
      let c = nat_cmp acc.mag tmp in
      if c >= 0 then nat_sub_from_bigger acc.mag tmp
      else begin
        nat_sub_rev acc.mag tmp;
        acc.neg <- true
      end
  end

let pidigits n =
  let acc = { neg = false; mag = nat_make 8 } in
  let den = nat_of_int 1 in
  let num = nat_of_int 1 in
  let tmp1 = nat_make 8 in
  let tmp2 = nat_make 8 in
  let k = ref 0 in
  let emitted = ref 0 in
  let line = Bytes.create 10 in
  let col = ref 0 in
  let buf = Buffer.create (max 64 (n * 2)) in

  while !emitted < n do
    incr k;
    let kv = !k in
    let k2 = (kv lsl 1) + 1 in
    acc_add_nat_mul acc num 2 tmp1;
    nat_mul_small acc.mag k2;
    if acc.mag.len = 0 then acc.neg <- false;
    nat_mul_small den k2;
    nat_mul_small num kv;
    if (not acc.neg) && nat_cmp acc.mag num >= 0 then begin
      nat_copy tmp1 acc.mag;
      nat_add_mul_small tmp1 num 3;
      let d3 = nat_divmod_small tmp1 den tmp2 in
      nat_add_to tmp1 num;
      if nat_cmp tmp1 den < 0 then begin
        Bytes.set line !col (Char.chr (48 + d3));
        incr col;
        incr emitted;
        if !col = 10 then begin
          Buffer.add_subbytes buf line 0 10;
          Buffer.add_string buf "\t:";
          Buffer.add_string buf (string_of_int !emitted);
          Buffer.add_char buf '\n';
          col := 0
        end;
        acc_sub_nat_mul acc den d3 tmp1;
        nat_mul_small acc.mag 10;
        if acc.mag.len = 0 then acc.neg <- false;
        nat_mul_small num 10
      end
    end
  done;

  if !col > 0 then begin
    Buffer.add_subbytes buf line 0 !col;
    for _ = !col to 9 do
      Buffer.add_char buf ' '
    done;
    Buffer.add_string buf "\t:";
    Buffer.add_string buf (string_of_int !emitted);
    Buffer.add_char buf '\n'
  end;
  Buffer.output_buffer stdout buf;
  flush stdout

let () =
  let n = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 30 in
  pidigits n
