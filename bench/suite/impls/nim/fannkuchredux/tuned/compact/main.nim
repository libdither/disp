import std/[algorithm, os, sequtils, strutils]

let n = parseInt((commandLineParams() & "7")[0])
var order = toSeq(0..<max(n, 1))
var sum, best: int
var sign = 1

proc visit(k: int) =
  if k > 1:
    for _ in 1..k:
      visit(k - 1)
      order.rotateLeft(0..<k, 1)
  else:
    var p = order
    var flips = 0
    while p[0] > 0:
      p.reverse(0, p[0])
      inc flips
    best = max(best, flips)
    sum += sign * flips
    sign = -sign

visit(n)
echo sum
echo "Pfannkuchen(", n, ") = ", best
