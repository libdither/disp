import Base
import ./Real.bend as F

def argument(args: List<String>) -> U32:
  match args:
    case Con{_, Con{s, _}}:
      Maybe.default(&2, U32, U32.read(s), 200)
    case _:
      200

def orbit(n: Nat, +cr: F.Real, +ci: F.Real, +x: F.Real, +y: F.Real, +xx: F.Real, +yy: F.Real, outside: Bool) -> U32:
  match n outside:
    case _ True{}:
      0
    case 0n False{}:
      1
    case 1n+p False{}:
      +u = F.add(F.sub(xx, yy), cr)
      +v = F.add(F.mul(F.scale(x), y), ci)
      +a = F.mul(u, u)
      +b = F.mul(v, v)
      orbit(p, cr, ci, u, v, a, b, F.less(F.integer(4), F.add(a, b)))

def interior(+x: F.Real, +y: F.Real) -> Bool:
  +a = F.add(x, F.one())
  +b = F.sub(x, F.R{False{}, 1022, 33554432, 0})
  +yy = F.mul(y, y)
  +q = F.add(F.mul(b, b), yy)
  bulb = F.less(F.add(F.mul(a, a), yy), F.R{False{}, 1020, 33554432, 0})
  card = F.less(F.mul(q, F.add(q, b)), F.mul(yy, F.R{False{}, 1022, 33554432, 0}))
  bulb || card

def escape(+x: F.Real, +y: F.Real) -> U32:
  +a = F.mul(x, x)
  +b = F.mul(y, y)
  orbit(49n, x, y, x, y, a, b, F.less(F.integer(4), F.add(a, b)))

def select(x: F.Real, y: F.Real, inside: Bool) -> U32:
  match inside:
    case True{}:
      1
    case False{}:
      escape(x, y)

def pixel(+x: F.Real, +y: F.Real) -> U32:
  select(x, y, interior(x, y))

def pix_if(in_bounds: Bool, +x: U32, +step_e: U32, +step_h: U32, +step_l: U32, +ci: F.Real) -> U32:
  match in_bounds:
    case False{}:
      0
    case True{}:
      cr = F.sub(F.mul(F.integer(x), F.R{False{}, step_e, step_h, step_l}), F.R{False{}, 1024, 50331648, 0})
      pixel(cr, ci)

def byte_loop(rem: Nat, +x: U32, +n: U32, +step_e: U32, +step_h: U32, +step_l: U32, +ci: F.Real, acc: U32) -> U32:
  match rem:
    case 0n:
      acc
    case 1n+p:
      bit = pix_if((x < n : U32), x, step_e, step_h, step_l, ci)
      byte_loop(p, U32.inc(x), n, step_e, step_h, step_l, ci, U32.or(U32.shl(acc), bit))

def compute_byte(+bidx: U32, +bpr: U32, +n: U32, +step_e: U32, +step_h: U32, +step_l: U32) -> U32:
  +y = (bidx / bpr : U32)
  +x0 = U32.shln((bidx % bpr : U32), 3n)
  ci = F.sub(F.mul(F.integer(y), F.R{False{}, step_e, step_h, step_l}), F.one())
  byte_loop(8n, x0, n, step_e, step_h, step_l, ci, 0)

def compute_range(cnt: Nat, +last_idx: U32, +bpr: U32, +n: U32, +step_e: U32, +step_h: U32, +step_l: U32, acc: +List<U32>) -> +List<U32>:
  match cnt:
    case 0n:
      acc
    case 1n+p:
      b = compute_byte(last_idx, bpr, n, step_e, step_h, step_l)
      compute_range(p, U32.sub(last_idx, 1), bpr, n, step_e, step_h, step_l, b <> acc)

type Chunk is Data:
  CEmpty{}
  CLeaf{xs: +List<U32>}
  CNode{a: Chunk, b: Chunk, c: Chunk, d: Chunk}

def leaf_range(+start: U32, +len: U32, +bpr: U32, +n: U32, +step_e: U32, +step_h: U32, +step_l: U32, empty: Bool) -> Chunk:
  match empty:
    case True{}:
      CEmpty{}
    case False{}:
      CLeaf{compute_range(U32.to_nat(len), U32.sub(U32.add(start, len), 1), bpr, n, step_e, step_h, step_l, [])}

def fork_bytes(+k: Nat, +start: U32, +len: U32, +bpr: U32, +n: U32, +step_e: U32, +step_h: U32, +step_l: U32) -> Chunk:
  match k:
    case 0n:
      leaf_range(start, len, bpr, n, step_e, step_h, step_l, U32.is_zero(len))
    case 1n+p:
      +q1 = (len / 4 : U32)
      +q2 = ((len - q1) / 3 : U32)
      +q3 = ((len - q1 - q2) / 2 : U32)
      +q4 = (len - q1 - q2 - q3 : U32)
      +s1 = (start + q1 : U32)
      +s2 = (s1 + q2 : U32)
      +s3 = (s2 + q3 : U32)
      a b c d = fork_bytes(p, start, q1, bpr, n, step_e, step_h, step_l)
        fork_bytes(p, s1, q2, bpr, n, step_e, step_h, step_l)
        fork_bytes(p, s2, q3, bpr, n, step_e, step_h, step_l)
        fork_bytes(p, s3, q4, bpr, n, step_e, step_h, step_l)
      CNode{a, b, c, d}

def rev_into(xs: +List<U32>, acc: +List<U32>) -> +List<U32>:
  match xs:
    case Nil{}:
      acc
    case Con{x, t}:
      rev_into(t, x <> acc)

def append_list(xs: +List<U32>, tail: +List<U32>) -> +List<U32>:
  rev_into(List.reverse(&2, U32, xs), tail)

def flatten(c: Chunk, tail: +List<U32>) -> +List<U32>:
  match c:
    case CEmpty{}:
      tail
    case CLeaf{xs}:
      append_list(xs, tail)
    case CNode{a, b, c, d}:
      flatten(a, flatten(b, flatten(c, flatten(d, tail))))

def run_gpu(total: U32, bpr: U32, n: U32, step: F.Real) -> Chunk:
  F.R{_, se, sh, sl} = step
  fork_bytes!(7n, 0, total, bpr, n, se, sh, sl)

def close(pair: File & Result<&1, &1, U32 & String, Unit>) -> IO(Unit):
  (f, r) = pair
  do IO<Unit>:
    File.close(f)
    IO.pass(Unit, r)

def solve(+n: U32) -> IO(Unit):
  +bpr = ((n + 7) / 8 : U32)
  total = (n * bpr : U32)
  step = F.div(F.integer(2), F.integer(n))
  bytes = flatten(run_gpu(total, bpr, n, step), [])
  do IO<Unit>:
    IO.print("P4\n" ++ U32.show(n) ++ " " ++ U32.show(n))
    f : File <- IO.try(File, File.open("/dev/stdout", "a"))
    res : File & Result<&1, &1, U32 & String, Unit> <- File.write_bytes(f, bytes)
    close(res)

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<String> <- IO.args()
    solve(argument(args))
