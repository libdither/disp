import std/[os, strutils]

type Tree = ref object
  left, right: Tree

proc build(depth: int): Tree =
  result = Tree()
  if depth > 0:
    result.left = build(depth - 1)
    result.right = build(depth - 1)

proc check(tree: Tree): int =
  if tree.left.isNil: return 1
  1 + tree.left.check + tree.right.check

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 10
let depth = max(6, n)
echo "stretch tree of depth ", depth + 1, "\t check: ", build(depth + 1).check
let longLived = build(depth)
for d in countup(4, depth, 2):
  let iterations = 1 shl (depth - d + 4)
  var total = 0
  for _ in 0 ..< iterations:
    total += build(d).check
  echo iterations, "\t trees of depth ", d, "\t check: ", total
echo "long lived tree of depth ", depth, "\t check: ", longLived.check
