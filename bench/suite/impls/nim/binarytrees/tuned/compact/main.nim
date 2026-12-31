import std/[math, os, sequtils, strutils]

type Tree = object
  kids: seq[Tree]

proc tree(d: int): Tree =
  if d > 0: result.kids = @[tree(d - 1), tree(d - 1)]

proc check(t: Tree): int =
  result = 1
  for kid in t.kids: result += kid.check

let n = max(6, parseInt((commandLineParams() & "10")[0]))
echo "stretch tree of depth ", n + 1, "\t check: ", tree(n + 1).check
let kept = tree(n)
for d in countup(4, n, 2):
  let count = 1 shl (n + 4 - d)
  echo count, "\t trees of depth ", d, "\t check: ", sum(newSeqWith(count, tree(d).check))
echo "long lived tree of depth ", n, "\t check: ", kept.check
