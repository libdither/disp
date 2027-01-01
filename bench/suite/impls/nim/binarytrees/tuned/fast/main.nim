import std/[os, strutils]

type Node = object
  left, right: ptr Node

proc build(pool: var seq[Node], depth: int, cursor: var int): ptr Node =
  result = addr pool[cursor]
  inc cursor
  if depth == 0:
    result[] = Node()
  else:
    result.left = build(pool, depth - 1, cursor)
    result.right = build(pool, depth - 1, cursor)

proc check(node: ptr Node): int =
  if node.left == nil: return 1
  1 + check(node.left) + check(node.right)

proc total(depth, iterations: int): int =
  var pool = newSeq[Node]((1 shl (depth + 1)) - 1)
  for _ in 1..iterations:
    var cursor = 0
    result += build(pool, depth, cursor).check

let n = max(6, if paramCount() > 0: parseInt(paramStr(1)) else: 10)
echo "stretch tree of depth ", n + 1, "\t check: ", total(n + 1, 1)
var kept = newSeq[Node]((1 shl (n + 1)) - 1)
var cursor = 0
let root = build(kept, n, cursor)
for d in countup(4, n, 2):
  let count = 1 shl (n + 4 - d)
  echo count, "\t trees of depth ", d, "\t check: ", total(d, count)
echo "long lived tree of depth ", n, "\t check: ", root.check
