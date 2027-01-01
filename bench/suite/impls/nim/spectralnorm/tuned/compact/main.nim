import std/[math, os, sequtils, strutils]

let n = parseInt((commandLineParams() & "100")[0])
proc mul(u: seq[float], trans = false): seq[float] =
  result = newSeq[float](n)
  for i, y in result.mpairs:
    for j, x in u:
      let s = i + j
      let d = s * (s + 1) div 2 + (if trans: j else: i) + 1
      y += (1 / d) * x

var u = newSeqWith(n, 1.0)
var v = u
for _ in 1..20:
  v = u
  u = v.mul.mul(true)
var uv, vv: float
for i, x in v:
  uv += u[i] * x
  vv += x * x
echo formatFloat(sqrt(uv / vv), ffDecimal, 9)
