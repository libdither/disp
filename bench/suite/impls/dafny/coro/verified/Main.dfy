ghost predicate IsPrime(p: int) {
  p >= 2 && forall d :: 2 <= d < p ==> p % d != 0
}

datatype FilterChain = Empty | Filter(prime: int, prev: FilterChain)

ghost predicate InChain(c: FilterChain, q: int)
  decreases c
{
  match c
  case Empty => false
  case Filter(p, prev) => p == q || InChain(prev, q)
}

ghost predicate AllGe2(c: FilterChain)
  decreases c
{
  match c
  case Empty => true
  case Filter(p, prev) => p >= 2 && AllGe2(prev)
}

function Passes(c: FilterChain, x: int): bool
  requires AllGe2(c)
  decreases c
{
  match c
  case Empty => true
  case Filter(p, prev) => Passes(prev, x) && x % p != 0
}

lemma PassesImpliesNotDiv(c: FilterChain, x: int, q: int)
  requires AllGe2(c) && Passes(c, x) && InChain(c, q)
  ensures q >= 2 && x % q != 0
  decreases c
{
  match c
  case Empty =>
  case Filter(p, prev) =>
    if p != q {
      PassesImpliesNotDiv(prev, x, q);
    }
}

lemma NotDivImpliesPasses(c: FilterChain, x: int)
  requires AllGe2(c)
  requires forall q :: InChain(c, q) ==> q >= 2 && x % q != 0
  ensures Passes(c, x)
  decreases c
{
  match c
  case Empty =>
  case Filter(p, prev) =>
    assert InChain(c, p);
    forall q | InChain(prev, q)
      ensures q >= 2 && x % q != 0
    {
      assert InChain(c, q);
    }
    NotDivImpliesPasses(prev, x);
}

lemma FailingFilterGivesDivisor(c: FilterChain, x: int)
  requires AllGe2(c) && !Passes(c, x)
  ensures exists q :: InChain(c, q) && q >= 2 && x % q == 0
  decreases c
{
  match c
  case Empty =>
  case Filter(p, prev) =>
    if !Passes(prev, x) {
      FailingFilterGivesDivisor(prev, x);
      var q :| InChain(prev, q) && q >= 2 && x % q == 0;
      assert InChain(c, q);
    } else {
      assert InChain(c, p) && p >= 2 && x % p == 0;
    }
}

ghost predicate ValidChain(c: FilterChain, limit: int) {
  AllGe2(c)
  && (forall q :: InChain(c, q) ==> IsPrime(q) && 2 <= q < limit)
  && (forall q :: 2 <= q < limit && IsPrime(q) ==> InChain(c, q))
}

ghost function ChainProduct(c: FilterChain): int
  requires AllGe2(c)
  ensures ChainProduct(c) >= 1
  decreases c
{
  match c
  case Empty => 1
  case Filter(p, prev) => p * ChainProduct(prev)
}

lemma DivModUnique(q: int, k: int, r: int)
  requires q >= 2 && 0 <= r < q
  ensures (q * k + r) / q == k && (q * k + r) % q == r
{
  var x := q * k + r;
  var d := x / q;
  var m := x % q;
  assert x == d * q + m && 0 <= m < q;
  assert q * (k - d) == m - r;
  if k > d {
    assert k - d >= 1;
    assert q * (k - d) >= q;
    assert false;
  } else if k < d {
    assert d - k >= 1;
    assert q * (d - k) >= q;
    assert false;
  }
  assert k == d;
}

lemma MulModZero(q: int, k: nat)
  requires q >= 2
  ensures (q * k) % q == 0
{
  DivModUnique(q, k, 0);
}

lemma MulPlusOneMod(q: int, k: nat)
  requires q >= 2
  ensures (q * k + 1) % q == 1
{
  DivModUnique(q, k, 1);
}

lemma ChainProductDivisibleByAll(c: FilterChain, q: int)
  requires AllGe2(c) && InChain(c, q)
  ensures q >= 2 && ChainProduct(c) % q == 0
  decreases c
{
  match c
  case Empty =>
  case Filter(p, prev) =>
    if p == q {
      MulModZero(q, ChainProduct(prev));
    } else {
      ChainProductDivisibleByAll(prev, q);
      var k := ChainProduct(prev) / q;
      assert k >= 0 && ChainProduct(prev) == q * k;
      assert ChainProduct(c) == q * (p * k);
      MulModZero(q, p * k);
    }
}

lemma EuclidBoundPasses(c: FilterChain)
  requires AllGe2(c)
  ensures Passes(c, ChainProduct(c) + 1)
{
  var prod := ChainProduct(c);
  forall q | InChain(c, q)
    ensures q >= 2 && (prod + 1) % q != 0
  {
    ChainProductDivisibleByAll(c, q);
    var k := prod / q;
    assert k >= 0 && prod == q * k;
    MulPlusOneMod(q, k);
  }
  NotDivImpliesPasses(c, prod + 1);
}

lemma DividesTrans(q: int, d: int, x: int)
  requires q >= 2 && d >= 2 && x >= 0 && d % q == 0 && x % d == 0
  ensures x % q == 0
{
  var k1 := x / d;
  var k2 := d / q;
  assert x == d * k1 && d == q * k2;
  assert x == q * (k2 * k1);
  DivModUnique(q, k2 * k1, 0);
}

lemma CompositeHasPrimeFactor(x: int)
  requires x >= 2 && !IsPrime(x)
  ensures exists q :: 2 <= q < x && IsPrime(q) && x % q == 0
  decreases x
{
  var d :| 2 <= d < x && x % d == 0;
  if IsPrime(d) {
    assert 2 <= d < x && IsPrime(d) && x % d == 0;
  } else {
    CompositeHasPrimeFactor(d);
    var q :| 2 <= q < d && IsPrime(q) && d % q == 0;
    DividesTrans(q, d, x);
    assert 2 <= q < x && IsPrime(q) && x % q == 0;
  }
}

lemma ExtendValidChainComposite(c: FilterChain, x: int)
  requires ValidChain(c, x) && x >= 2 && !IsPrime(x)
  ensures ValidChain(c, x + 1)
{}

lemma ExtendValidChainPrime(c: FilterChain, p: int)
  requires ValidChain(c, p) && IsPrime(p)
  ensures ValidChain(Filter(p, c), p + 1)
{
  var nextChain := Filter(p, c);
  forall q | InChain(nextChain, q)
    ensures IsPrime(q) && 2 <= q < p + 1
  {
    if q != p {
      assert InChain(c, q);
    }
  }
  forall q | 2 <= q < p + 1 && IsPrime(q)
    ensures InChain(nextChain, q)
  {
    if q < p {
      assert InChain(c, q);
    }
  }
}

method NextPrime(chain: FilterChain, start: int) returns (p: int)
  requires start >= 2
  requires ValidChain(chain, start)
  requires start <= ChainProduct(chain) + 1
  ensures p >= start
  ensures IsPrime(p)
  ensures ValidChain(Filter(p, chain), p + 1)
  ensures p + 1 <= ChainProduct(Filter(p, chain)) + 1
{
  ghost var bound := ChainProduct(chain) + 1;
  EuclidBoundPasses(chain);
  var cand := start;
  while !Passes(chain, cand)
    invariant start <= cand <= bound
    invariant ValidChain(chain, cand)
    decreases bound - cand
  {
    FailingFilterGivesDivisor(chain, cand);
    ghost var q :| InChain(chain, q) && q >= 2 && cand % q == 0;
    assert 2 <= q < cand;
    assert !IsPrime(cand);
    ExtendValidChainComposite(chain, cand);
    cand := cand + 1;
  }
  if !IsPrime(cand) {
    CompositeHasPrimeFactor(cand);
    ghost var q :| 2 <= q < cand && IsPrime(q) && cand % q == 0;
    assert InChain(chain, q);
    PassesImpliesNotDiv(chain, cand, q);
    assert false;
  }
  p := cand;
  ExtendValidChainPrime(chain, p);
  ghost var prod := ChainProduct(chain);
  assert prod >= 1 && p >= 2;
  assert p * prod == p + p * (prod - 1);
  assert p * prod >= p;
}

function ParseNatAux(s: string, i: nat, acc: nat): nat
  requires i <= |s|
  decreases |s| - i
{
  if i == |s| then acc
  else if '0' <= s[i] <= '9' then
    ParseNatAux(s, i + 1, acc * 10 + (s[i] as int - '0' as int))
  else acc
}

function ParseNat(s: string, fallback: nat): nat {
  if |s| == 0 then fallback else ParseNatAux(s, 0, 0)
}

method Main(args: seq<string>) {
  var n: nat := if |args| > 1 && |args[1]| > 0 then ParseNat(args[1], 100) else 100;
  var chain: FilterChain := Empty;
  var nextStart: int := 2;
  var count: nat := 0;

  while count < n
    invariant 0 <= count <= n
    invariant nextStart >= 2
    invariant ValidChain(chain, nextStart)
    invariant nextStart <= ChainProduct(chain) + 1
    decreases n - count
  {
    var p := NextPrime(chain, nextStart);
    assert IsPrime(p);
    print p, "\n";
    chain := Filter(p, chain);
    nextStart := p + 1;
    count := count + 1;
  }
}
