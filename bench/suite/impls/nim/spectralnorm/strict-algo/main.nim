import std/[math, os, sequtils, strutils]

proc multiply(input: seq[float], output: var seq[float], transpose: bool) =
  for i in 0 ..< input.len:
    var sum = 0.0
    for j, value in input:
      let s = i + j
      let denominator = s * (s + 1) div 2 + (if transpose: j else: i) + 1
      sum += (1.0 / float(denominator)) * value
    output[i] = sum

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 100
var u = newSeqWith(n, 1.0)
var v = newSeq[float](n)
var tmp = newSeq[float](n)
for _ in 0 ..< 10:
  multiply(u, tmp, false)
  multiply(tmp, v, true)
  multiply(v, tmp, false)
  multiply(tmp, u, true)
var uv, vv: float
for i in 0 ..< n:
  uv += u[i] * v[i]
  vv += v[i] * v[i]
echo formatFloat(sqrt(uv / vv), ffDecimal, 9)
