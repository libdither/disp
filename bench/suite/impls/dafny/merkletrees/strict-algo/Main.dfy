newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000
newtype i64 = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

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

function BuildTree(depth: i32, idx: bv64): MerkleNode
  decreases if depth >= 0 then depth as int else 0
{
  if depth <= 0 then
    Leaf(Mix64(idx ^ LEAF_SALT))
  else
    var l := BuildTree(depth - 1, idx << 1);
    var r := BuildTree(depth - 1, (idx << 1) | 1);
    Branch(NodeHash(l.h, r.h), l, r)
}

function VerifyTree(node: MerkleNode): i64 {
  match node
  case Leaf(_) => 1
  case Branch(h, l, r) =>
    var lc := VerifyTree(l);
    var rc := VerifyTree(r);
    if lc == 0 || rc == 0 || h != NodeHash(l.h, r.h) then 0
    else 1 + lc + rc
}

function ParseInt(s: string, fallback: int): int {
  if |s| == 0 then fallback else ParseIntAux(s, 0, 0, false)
}

function ParseIntAux(s: string, i: nat, acc: int, seen: bool): int
  decreases |s| - i
{
  if i >= |s| then (if seen then acc else 0)
  else if '0' <= s[i] <= '9' then
    ParseIntAux(s, i + 1, acc * 10 + (s[i] as int - '0' as int), true)
  else if seen then acc
  else ParseIntAux(s, i + 1, acc, false)
}

method FormatHex16(v: bv64) returns (out: string) {
  var hex := "0123456789abcdef";
  var s := new char[16];
  var i := 0;
  while i < 16 {
    var shift := (15 - i) * 4;
    var nib := ((v >> shift) & 0xf) as int;
    s[i] := hex[nib];
    i := i + 1;
  }
  out := s[..];
}

method Main(args: seq<string>) {
  var depth := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 10) else 10) as i32;
  var root := BuildTree(depth, 0);
  var verified := VerifyTree(root);
  var hexStr := FormatHex16(root.h);
  print hexStr, " ", verified, "\n";
}
