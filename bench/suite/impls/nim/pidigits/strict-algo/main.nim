import std/[os, strutils]

type Limbs = seq[uint32]

proc less(a, b: Limbs): bool =
  if a.len != b.len: return a.len < b.len
  for i in countdown(a.high, 0):
    if a[i] != b[i]: return a[i] < b[i]

proc multiply(a: var Limbs, factor: int) =
  var carry = 0'u64
  for word in a.mitems:
    let product = word.uint64 * factor.uint64 + carry
    word = uint32(product and 0xffffffff'u64)
    carry = product shr 32
  if carry != 0: a.add(uint32(carry))

proc addMultiple(a: var Limbs, b: Limbs, factor: int) =
  a.setLen(max(a.len, b.len))
  var carry = 0'u64
  for i in 0 ..< a.len:
    var sum = a[i].uint64 + carry
    if i < b.len: sum += b[i].uint64 * factor.uint64
    a[i] = uint32(sum and 0xffffffff'u64)
    carry = sum shr 32
  if carry != 0: a.add(uint32(carry))

proc subtract(a: var Limbs, b: Limbs) =
  var borrow = 0'i64
  for i in 0 ..< a.len:
    var diff = a[i].int64 - borrow
    if i < b.len: diff -= b[i].int64
    borrow = int64(diff < 0)
    a[i] = uint32(diff and 0xffffffff'i64)
  while a.len > 1 and a[^1] == 0: a.setLen(a.len - 1)

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 30
var num = @[1'u32]
var den = @[1'u32]
# Store acc + 3*num. Its next term is (2*k+1)*(acc+3*num) + (k-1)*num.
var biased = @[3'u32]
var k, emitted: int
while emitted < n:
  inc k
  biased.multiply(2 * k + 1)
  biased.addMultiple(num, k - 1)
  den.multiply(2 * k + 1)
  num.multiply(k)
  var four = num
  four.multiply(4)
  if biased.less(four): continue

  var remainder = biased
  var digit = 0
  while not remainder.less(den):
    remainder.subtract(den)
    inc digit
  var upper = remainder
  upper.addMultiple(num, 1)
  if not upper.less(den): continue

  stdout.write(digit)
  inc emitted
  if emitted mod 10 == 0 or emitted == n:
    echo repeat(' ', (10 - emitted mod 10) mod 10), "\t:", emitted
  biased = move(remainder)
  biased.multiply(10)
  num.multiply(10)
