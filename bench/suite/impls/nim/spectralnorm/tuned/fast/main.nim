import std/[math, os, sequtils, strutils]

type Vector = ptr UncheckedArray[float]

proc apply(matrix: seq[float], src, dst: Vector, n: int) =
  for j in 0..<n: dst[j] = 0
  for i in 0..<n:
    let row = cast[Vector](matrix[i * n].addr)
    var sum = 0.0
    for j in 0..<n: sum += row[j] * src[j]
    for j in 0..<n: dst[j] += row[j] * sum

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 100
var matrix = newSeq[float](n * n)
for i in 0..<n:
  for j in 0..<n:
    let s = i + j
    matrix[i * n + j] = 1 / (s * (s + 1) div 2 + i + 1)
var u = newSeqWith(n, 1.0)
var v = newSeq[float](n)
let a = cast[Vector](addr u[0])
let b = cast[Vector](addr v[0])
for _ in 1..10:
  apply(matrix, a, b, n)
  apply(matrix, b, a, n)
var uv, vv: float
for i in 0..<n:
  uv += u[i] * v[i]
  vv += v[i] * v[i]
echo formatFloat(sqrt(uv / vv), ffDecimal, 9)
