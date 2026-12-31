newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000
newtype i64 = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

class TreeNode {
  var left: TreeNode?
  var right: TreeNode?

  constructor(l: TreeNode?, r: TreeNode?) {
    left := l;
    right := r;
  }
}

method MakeTree(depth: i32) returns (node: TreeNode) {
  if depth <= 0 {
    node := new TreeNode(null, null);
  } else {
    var l := MakeTree(depth - 1);
    var r := MakeTree(depth - 1);
    node := new TreeNode(l, r);
  }
}

method CheckTree(node: TreeNode) returns (cnt: i64) {
  if node.left == null {
    cnt := 1;
  } else {
    var lc := CheckTree(node.left);
    var rc := CheckTree(node.right);
    cnt := 1 + lc + rc;
  }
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

method Main(args: seq<string>) {
  var nInt := if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 10) else 10;
  var minDepth: i32 := 4;
  var maxDepth: i32 := if nInt < 6 then 6 else nInt as i32;
  var stretchDepth: i32 := maxDepth + 1;

  var stretchTree := MakeTree(stretchDepth);
  var stretchChk := CheckTree(stretchTree);
  print "stretch tree of depth ", stretchDepth, "\t check: ", stretchChk, "\n";

  var longLivedTree := MakeTree(maxDepth);

  var depth: i32 := minDepth;
  while depth <= maxDepth {
    var shift := (maxDepth - depth + minDepth) as int;
    var iterations: i64 := (1 as bv64 << shift) as i64;
    var chk: i64 := 0;
    var it: i64 := 0;
    while it < iterations {
      var t := MakeTree(depth);
      var c := CheckTree(t);
      chk := chk + c;
      it := it + 1;
    }
    print iterations, "\t trees of depth ", depth, "\t check: ", chk, "\n";
    depth := depth + 2;
  }

  var longChk := CheckTree(longLivedTree);
  print "long lived tree of depth ", maxDepth, "\t check: ", longChk, "\n";
}
