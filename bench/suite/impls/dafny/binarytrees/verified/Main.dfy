datatype Tree = Leaf | Node(left: Tree, right: Tree)

ghost function Pow2(k: nat): nat
  decreases k
{
  if k == 0 then 1 else 2 * Pow2(k - 1)
}

lemma Pow2Positive(k: nat)
  ensures Pow2(k) >= 1
  decreases k
{
  if k > 0 {
    Pow2Positive(k - 1);
  }
}

ghost predicate PerfectTree(t: Tree, d: nat)
  decreases d
{
  if d == 0 then t.Leaf?
  else t.Node? && PerfectTree(t.left, d - 1) && PerfectTree(t.right, d - 1)
}

function CheckTreeSpec(t: Tree): nat
  decreases t
{
  match t
  case Leaf => 1
  case Node(l, r) => 1 + CheckTreeSpec(l) + CheckTreeSpec(r)
}

lemma PerfectTreeCount(t: Tree, d: nat)
  requires PerfectTree(t, d)
  ensures CheckTreeSpec(t) == Pow2(d + 1) - 1
  decreases d
{
  if d == 0 {
  } else {
    PerfectTreeCount(t.left, d - 1);
    PerfectTreeCount(t.right, d - 1);
    Pow2Positive(d);
  }
}

method MakeTree(depth: nat) returns (t: Tree)
  ensures PerfectTree(t, depth)
  ensures CheckTreeSpec(t) == Pow2(depth + 1) - 1
  decreases depth
{
  if depth == 0 {
    t := Leaf;
  } else {
    var l := MakeTree(depth - 1);
    var r := MakeTree(depth - 1);
    t := Node(l, r);
  }
  PerfectTreeCount(t, depth);
}

method CheckTree(t: Tree) returns (cnt: nat)
  ensures cnt == CheckTreeSpec(t)
  ensures cnt >= 1
  decreases t
{
  match t
  case Leaf =>
    cnt := 1;
  case Node(l, r) =>
    var lc := CheckTree(l);
    var rc := CheckTree(r);
    cnt := 1 + lc + rc;
}

method ComputePow2(k: nat) returns (res: nat)
  ensures res == Pow2(k)
  ensures res >= 1
{
  res := 1;
  var i: nat := 0;
  while i < k
    invariant 0 <= i <= k
    invariant res == Pow2(i)
    decreases k - i
  {
    res := res * 2;
    i := i + 1;
  }
  Pow2Positive(k);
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
  var n: nat := if |args| > 1 && |args[1]| > 0 then ParseNat(args[1], 10) else 10;
  var minDepth: nat := 4;
  var maxDepth: nat := if n < minDepth + 2 then minDepth + 2 else n;
  var stretchDepth: nat := maxDepth + 1;

  var stretchTree := MakeTree(stretchDepth);
  var stretchChk := CheckTree(stretchTree);
  assert stretchChk == Pow2(stretchDepth + 1) - 1;
  print "stretch tree of depth ", stretchDepth, "\t check: ", stretchChk, "\n";

  var longLivedTree := MakeTree(maxDepth);

  var depth: nat := minDepth;
  while depth <= maxDepth
    invariant minDepth <= depth
    invariant (depth - minDepth) % 2 == 0
    decreases if depth <= maxDepth then maxDepth - depth + 2 else 0
  {
    var iterations := ComputePow2(maxDepth - depth + minDepth);
    var chk: nat := 0;
    var it: nat := 0;
    while it < iterations
      invariant 0 <= it <= iterations
      invariant chk == it * (Pow2(depth + 1) - 1)
      decreases iterations - it
    {
      var t := MakeTree(depth);
      var c := CheckTree(t);
      assert c == Pow2(depth + 1) - 1;
      chk := chk + c;
      it := it + 1;
    }
    assert chk == iterations * (Pow2(depth + 1) - 1);
    print iterations, "\t trees of depth ", depth, "\t check: ", chk, "\n";
    depth := depth + 2;
  }

  var longChk := CheckTree(longLivedTree);
  assert longChk == Pow2(maxDepth + 1) - 1;
  print "long lived tree of depth ", maxDepth, "\t check: ", longChk, "\n";
}
