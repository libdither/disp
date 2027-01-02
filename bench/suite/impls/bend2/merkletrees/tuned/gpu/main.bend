import Base

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 10)
    case _:
      10

type Wide is Data:
  W{hi: U32, lo: U32}

def xor(a: Wide, b: Wide) -> Wide:
  W{ah, al} = a
  W{bh, bl} = b
  W{U32.xor(ah, bh), U32.xor(al, bl)}

def high(+a: U32, +b: U32) -> U32:
  +x = U32.and(a, 65535)
  +y = U32.shrn(a, 16n)
  +u = U32.and(b, 65535)
  +v = U32.shrn(b, 16n)
  +mid = (y * u + U32.shrn(U32.mul(x, u), 16n) : U32)
  carry = U32.shrn((x * v + U32.and(mid, 65535) : U32), 16n)
  (y * v + U32.shrn(mid, 16n) + carry : U32)

def times(a: Wide, b: Wide) -> Wide:
  W{ah, +al} = a
  W{bh, +bl} = b
  W{(high(al, bl) + ah * bl + bh * al : U32), U32.mul(al, bl)}

def right(a: Wide, +n: Nat) -> Wide:
  W{+hi, lo} = a
  W{U32.shrn(hi, n), U32.or(U32.shrn(lo, n), U32.shln(hi, Nat.sub(32n, n)))}

def rotate(a: Wide, +n: Nat) -> Wide:
  W{+hi, +lo} = a
  +m = Nat.sub(32n, n)
  W{U32.or(U32.shln(hi, n), U32.shrn(lo, m)), U32.or(U32.shln(lo, n), U32.shrn(hi, m))}

def mix(+x: Wide) -> Wide:
  +y = times(xor(x, right(x, 30n)), W{3210233709, 484763065})
  +z = times(xor(y, right(y, 27n)), W{2496678331, 321982955})
  xor(z, right(z, 31n))

def digest(l: Wide, r: Wide) -> Wide:
  mix(xor(xor(l, rotate(r, 17n)), W{3518319154, 3516067075}))

def same(x: Wide, y: Wide) -> Bool:
  W{a, b} = x
  W{c, d} = y
  U32.is_eq(a, c) && U32.is_eq(b, d)

type Tree is Data:
  Leaf{value: Wide}
  Fork{value: Wide, l: Tree, r: Tree}

def join(l: Tree, r: Tree) -> Tree:
  match l r:
    case Leaf{+lh} Leaf{+rh}:
      Fork{digest(lh, rh), Leaf{lh}, Leaf{rh}}
    case Leaf{+lh} Fork{+rh, rl, rr}:
      Fork{digest(lh, rh), Leaf{lh}, Fork{rh, rl, rr}}
    case Fork{+lh, ll, lr} Leaf{+rh}:
      Fork{digest(lh, rh), Fork{lh, ll, lr}, Leaf{rh}}
    case Fork{+lh, ll, lr} Fork{+rh, rl, rr}:
      Fork{digest(lh, rh), Fork{lh, ll, lr}, Fork{rh, rl, rr}}

def build_seq(+depth: Nat, +i: U32) -> Tree:
  match depth:
    case 0n:
      Leaf{mix(xor(W{0, i}, W{2654435769, 2135587861}))}
    case 1n+n:
      join(build_seq(n, U32.shl(i)), build_seq(n, U32.inc(U32.shl(i))))

def par_build(+fk: Nat, +depth: Nat, +i: U32) -> Tree:
  match fk depth:
    case 0n d:
      build_seq(d, i)
    case 1n+fp 2n+d:
      +i0 = U32.shln(i, 2n)
      a b c e = par_build(fp, d, i0) par_build(fp, d, (i0 + 1 : U32))
        par_build(fp, d, (i0 + 2 : U32)) par_build(fp, d, (i0 + 3 : U32))
      join(join(a, b), join(c, e))
    case _ d:
      build_seq(d, i)

type VRes is Data:
  VR{hash: Wide, cnt: U32}

def combine_ver(+h: Wide, va: VRes, vb: VRes) -> VRes:
  VR{lh, +lc} = va
  VR{rh, +rc} = vb
  ok = same(h, digest(lh, rh)) && (lc > 0 : U32) && (rc > 0 : U32)
  VR{h, Bool.pick(U32, ok, (1 + lc + rc : U32), 0)}

def verify_seq(t: Tree) -> VRes:
  match t:
    case Leaf{h}:
      VR{h, 1}
    case Fork{h, l, r}:
      combine_ver(h, verify_seq(l), verify_seq(r))

def par_verify(+fk: Nat, t: Tree) -> VRes:
  match fk t:
    case 0n tree:
      verify_seq(tree)
    case 1n+fp Fork{h, Fork{hl, a, b}, Fork{hr, c, d}}:
      va vb vc vd = par_verify(fp, a) par_verify(fp, b) par_verify(fp, c) par_verify(fp, d)
      combine_ver(h, combine_ver(hl, va, vb), combine_ver(hr, vc, vd))
    case _ tree:
      verify_seq(tree)

def solve_gpu(+fk: Nat, +depth: Nat) -> VRes:
  t = par_build(fk, depth, 0)
  par_verify(fk, t)

def hex8(x: U32) -> String:
  +s = U32.hex(x)
  String.repeat("0", Nat.sub(8n, String.length(s))) ++ s

def hex(a: Wide) -> String:
  W{hi, lo} = a
  hex8(hi) ++ hex8(lo)

def show_res(r: VRes) -> IO(Unit):
  VR{h, cnt} = r
  IO.print(hex(h) ++ " " ++ U32.show(cnt))

def solve(n: U32) -> IO(Unit):
  show_res(solve_gpu!(7n, U32.to_nat(n)))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
