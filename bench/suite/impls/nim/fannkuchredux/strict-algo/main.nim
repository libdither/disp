import std/[os, sequtils, strutils]

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 7
var order = toSeq(0 ..< n)
var counts = toSeq(1 .. n)
var perm = newSeq[int](n)
var checksum, best: int
var sign = 1
while true:
  for i in 0 ..< n:
    perm[i] = order[i]
  var flips = 0
  while perm[0] != 0:
    let k = perm[0]
    for i in 0 ..< (k + 1) div 2:
      swap(perm[i], perm[k - i])
    inc flips
  best = max(best, flips)
  checksum += sign * flips
  sign = -sign
  var r = 1
  while r < n:
    let first = order[0]
    for i in 0 ..< r:
      order[i] = order[i + 1]
    order[r] = first
    dec counts[r]
    if counts[r] > 0: break
    counts[r] = r + 1
    inc r
  if r == n: break
echo checksum
echo "Pfannkuchen(", n, ") = ", best
