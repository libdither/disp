import std/[os, strutils]

type Stage = ref object
  prime: int
  next: Stage

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 100
var first, last: Stage
var candidate = 1
for _ in 0 ..< n:
  while true:
    inc candidate
    var stage = first
    while stage != nil and candidate mod stage.prime != 0:
      stage = stage.next
    if stage == nil: break
  echo candidate
  let filter = Stage(prime: candidate)
  if last == nil:
    first = filter
  else:
    last.next = filter
  last = filter
