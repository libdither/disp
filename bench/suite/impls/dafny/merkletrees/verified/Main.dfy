const LEAF_SALT: bv64 := 0x9E3779B97F4A7C15
const NODE_SALT: bv64 := 0xD1B54A32D192ED03

datatype MerkleNode = Leaf(h: bv64) | Branch(h: bv64, left: MerkleNode, right: MerkleNode)

function Mix64(x0: bv64): bv64 {
  var x1 := (x0 ^ (x0 >> 30)) * 0xBF58476D1CE4E5B9;
  var x2 := (x1 ^ (x1 >> 27)) * 0x94D049BB133111EB;
  x2 ^ (x2 >> 31)
}

function NodeHash(lh: bv64, rh: bv64): bv64 {
  var rot := (rh << 17) | (rh >> 47);
  Mix64(lh ^ rot ^ NODE_SALT)
}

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

ghost predicate ValidMerkle(node: MerkleNode)
  decreases node
{
  match node
  case Leaf(_) => true
  case Branch(h, l, r) => ValidMerkle(l) && ValidMerkle(r) && h == NodeHash(l.h, r.h)
}

ghost function NodeCount(node: MerkleNode): nat
  decreases node
{
  match node
  case Leaf(_) => 1
  case Branch(_, l, r) => 1 + NodeCount(l) + NodeCount(r)
}

lemma NodeCountPositive(node: MerkleNode)
  ensures NodeCount(node) >= 1
  decreases node
{
  match node
  case Leaf(_) =>
  case Branch(_, l, r) =>
    NodeCountPositive(l);
    NodeCountPositive(r);
}

function BuildTree(depth: nat, idx: bv64): (res: MerkleNode)
  ensures ValidMerkle(res)
  ensures NodeCount(res) == Pow2(depth + 1) - 1
  decreases depth
{
  if depth == 0 then
    Leaf(Mix64(idx ^ LEAF_SALT))
  else
    var l := BuildTree(depth - 1, idx << 1);
    var r := BuildTree(depth - 1, (idx << 1) | 1);
    Branch(NodeHash(l.h, r.h), l, r)
}

function VerifyTree(node: MerkleNode): (cnt: nat)
  ensures ValidMerkle(node) ==> cnt == NodeCount(node) && cnt >= 1
  ensures !ValidMerkle(node) ==> cnt == 0
  decreases node
{
  match node
  case Leaf(_) => 1
  case Branch(h, l, r) =>
    var lc := VerifyTree(l);
    var rc := VerifyTree(r);
    if lc == 0 || rc == 0 || h != NodeHash(l.h, r.h) then 0
    else 1 + lc + rc
}

lemma BuildThenVerifySoundAndComplete(depth: nat, idx: bv64)
  ensures var root := BuildTree(depth, idx);
          ValidMerkle(root) && VerifyTree(root) == Pow2(depth + 1) - 1
{
  var root := BuildTree(depth, idx);
  Pow2Positive(depth + 1);
  assert ValidMerkle(root);
  assert VerifyTree(root) == NodeCount(root);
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

method FormatHex16(v: bv64) returns (out: string)
  ensures |out| == 16
{
  var hex := "0123456789abcdef";
  var s := new char[16];
  var i: nat := 0;
  while i < 16
    invariant 0 <= i <= 16
    decreases 16 - i
  {
    var shift: nat := (15 - i) * 4;
    var nib: nat := ((v >> shift) & 0xf) as nat;
    assert nib < 16;
    s[i] := hex[nib];
    i := i + 1;
  }
  out := s[..];
}

method Main(args: seq<string>) {
  var depth: nat := if |args| > 1 && |args[1]| > 0 then ParseNat(args[1], 10) else 10;
  BuildThenVerifySoundAndComplete(depth, 0);
  var root := BuildTree(depth, 0);
  var verified := VerifyTree(root);
  assert verified == Pow2(depth + 1) - 1;
  var hexStr := FormatHex16(root.h);
  print hexStr, " ", verified, "\n";
}
