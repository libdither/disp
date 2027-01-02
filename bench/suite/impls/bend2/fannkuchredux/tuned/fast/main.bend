import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 7)
    case _:
      7

type P16 is Data:
  P{lo: U32, hi: U32}

type State is Data:
  S{plo: U32, phi: U32, clo: U32, chi: U32}

type Res is Data:
  R{chk: U32, mx: U32}

def get4_sel(small: Bool, lo: U32, hi: U32, +i: U32) -> U32:
  match small:
    case True{}:
      U32.and(U32.shrn(lo, U32.to_nat(U32.shln(i, 2n))), 15)
    case False{}:
      U32.and(U32.shrn(hi, U32.to_nat(U32.shln((i - 8 : U32), 2n))), 15)

def get4(lo: U32, hi: U32, +i: U32) -> U32:
  get4_sel((i < 8 : U32), lo, hi, i)

def set_nib(w: U32, +idx: U32, val: U32) -> U32:
  +sh = U32.to_nat(U32.shln(idx, 2n))
  U32.or(U32.and(w, U32.xor(4294967295, U32.shln(15, sh))), U32.shln(val, sh))

def set4_lo_sel(small: Bool, lo: U32, +i: U32, val: U32) -> U32:
  match small:
    case True{}:
      set_nib(lo, i, val)
    case False{}:
      lo

def set4_hi_sel(small: Bool, hi: U32, +i: U32, val: U32) -> U32:
  match small:
    case True{}:
      hi
    case False{}:
      set_nib(hi, (i - 8 : U32), val)

def set4_lo(lo: U32, +i: U32, val: U32) -> U32:
  set4_lo_sel((i < 8 : U32), lo, i, val)

def set4_hi(hi: U32, +i: U32, val: U32) -> U32:
  set4_hi_sel((i < 8 : U32), hi, i, val)

def rev_loop(fuel: Nat, +lo: U32, +hi: U32, +l: U32, +r: U32, cont: Bool) -> P16:
  match fuel cont:
    case 1n+p True{}:
      +a = get4(lo, hi, l)
      +b = get4(lo, hi, r)
      lo1 = set4_lo(lo, l, b)
      hi1 = set4_hi(hi, l, b)
      lo2 = set4_lo(lo1, r, a)
      hi2 = set4_hi(hi1, r, a)
      +nl = (l + 1 : U32)
      +nr = (r - 1 : U32)
      rev_loop(p, lo2, hi2, nl, nr, (nl < nr : U32))
    case _ _:
      P{lo, hi}

def count_flips(fuel: Nat, p16: P16, done: Bool, acc: U32) -> U32:
  match fuel p16 done:
    case 1n+p P{+lo, +hi} False{}:
      +k = U32.and(lo, 15)
      nxt = rev_loop(8n, lo, hi, 0, k, (0 < k : U32))
      +nk = get4(lo, hi, k)
      count_flips(p, nxt, U32.is_zero(nk), (acc + 1 : U32))
    case _ _ _:
      acc

def mask_nibs(+cnt: U32, full: Bool) -> U32:
  match full:
    case True{}:
      4294967295
    case False{}:
      (U32.shln(1, U32.to_nat(U32.shln(cnt, 2n))) - 1 : U32)

def rot1_lo_sel(small: Bool, +lo: U32, hi: U32, +r: U32) -> U32:
  match small:
    case True{}:
      +cnt = (r + 1 : U32)
      +m = mask_nibs(cnt, U32.is_eq(cnt, 8))
      +low = U32.and(lo, m)
      rest = U32.and(lo, U32.xor(4294967295, m))
      p0 = U32.and(low, 15)
      rot = U32.or(U32.shrn(low, 4n), U32.shln(p0, U32.to_nat(U32.shln(r, 2n))))
      U32.or(rest, rot)
    case False{}:
      p8 = U32.and(hi, 15)
      U32.or(U32.shrn(lo, 4n), U32.shln(p8, 28n))

def rot1_hi_sel(small: Bool, lo: U32, +hi: U32, +r: U32) -> U32:
  match small:
    case True{}:
      hi
    case False{}:
      p0 = U32.and(lo, 15)
      +rm = (r - 8 : U32)
      +cnt = (rm + 1 : U32)
      +m = mask_nibs(cnt, U32.is_eq(cnt, 8))
      +hlow = U32.and(hi, m)
      hrest = U32.and(hi, U32.xor(4294967295, m))
      hrot = U32.or(U32.shrn(hlow, 4n), U32.shln(p0, U32.to_nat(U32.shln(rm, 2n))))
      U32.or(hrest, hrot)

def rot1_lo(lo: U32, hi: U32, +r: U32) -> U32:
  rot1_lo_sel((r < 8 : U32), lo, hi, r)

def rot1_hi(lo: U32, hi: U32, +r: U32) -> U32:
  rot1_hi_sel((r < 8 : U32), lo, hi, r)

def fact_nat(+n: Nat, acc: Nat) -> Nat:
  match n:
    case 0n:
      acc
    case 1n+p:
      fact_nat(p, Nat.mul(acc, 1n+p))

def next_loop(fuel: Nat, +r: U32, +n: U32, +plo: U32, +phi: U32, +clo: U32, +chi: U32, cont: Bool) -> State:
  match fuel cont:
    case 1n+p True{}:
      nplo = rot1_lo(plo, phi, r)
      nphi = rot1_hi(plo, phi, r)
      +c = (get4(clo, chi, r) + 1 : U32)
      +carry = (c > r : U32)
      +nv = Bool.pick(U32, carry, 0, c)
      nclo = set4_lo(clo, r, nv)
      nchi = set4_hi(chi, r, nv)
      +nr = (r + 1 : U32)
      next_loop(p, nr, n, nplo, nphi, nclo, nchi, carry && (nr < n : U32))
    case _ _:
      S{plo, phi, clo, chi}

def add_chk(even: Bool, chk: U32, fl: U32) -> U32:
  match even:
    case True{}:
      (chk + fl : U32)
    case False{}:
      (chk - fl : U32)

def chunk_loop(rem: Nat, +n: U32, st: State, +even: Bool, chk: U32, mx: U32) -> Res:
  match rem st:
    case 0n _:
      R{chk, mx}
    case 1n+p S{+plo, +phi, clo, chi}:
      +k0 = U32.and(plo, 15)
      +fl = count_flips(128n, P{plo, phi}, U32.is_zero(k0), 0)
      nchk = add_chk(even, chk, fl)
      nmx = U32.max(mx, fl)
      nst = next_loop(16n, 1, n, plo, phi, clo, chi, (1 < n : U32))
      chunk_loop(p, n, nst, Bool.not(even), nchk, nmx)

def signed(+x: U32) -> String:
  Bool.pick(String, (x > 2147483647 : U32), "-" ++ U32.show(U32.sub(0, x)), U32.show(x))

def show_fann(+n: U32, res: Res) -> IO(Unit):
  R{chk, mx} = res
  IO.print(signed(chk) ++ "\nPfannkuchen(" ++ U32.show(n) ++ ") = " ++ U32.show(mx))

def solve_checked(+n: U32, trivial: Bool) -> IO(Unit):
  match trivial:
    case True{}:
      IO.print("0\nPfannkuchen(" ++ U32.show(n) ++ ") = 0")
    case False{}:
      total = fact_nat(U32.to_nat(n), 1n)
      # Identity perm [0..7] = 0x76543210, [8..15] = 0xFEDCBA98
      res = chunk_loop(total, n, S{1985229328, 4275878552, 0, 0}, True{}, 0, 0)
      show_fann(n, res)

def solve(+n: U32) -> IO(Unit):
  solve_checked(n, (n <= 1 : U32))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
