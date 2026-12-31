import std/[algorithm, os, sequtils, strutils]

type Job = object
  n, rotation, checksum, best: int

proc run(job: ptr Job) {.thread.} =
  let n = job.n
  let limit = if n < 3: n else: n - 1
  var order = toSeq(0..<n)
  if n > 0: order.rotateLeft(job.rotation)
  var perm = newSeq[int](n)
  var count = newSeq[int](n)
  var checksum, best: int
  var sign = 1
  while n > 0:
    var k = order[0]
    if k > 0:
      for i in 1..<n: perm[i] = order[i]
      var flips = 0
      while k > 0:
        let next = perm[k]
        perm[k] = k
        var i = 1
        while i * 2 < k:
          swap(perm[i], perm[k - i])
          inc i
        k = next
        inc flips
      checksum += sign * flips
      best = max(best, flips)
    sign = -sign
    var r = 1
    while r < limit:
      let first = order[0]
      for i in 0..<r: order[i] = order[i + 1]
      order[r] = first
      inc count[r]
      if count[r] <= r: break
      count[r] = 0
      inc r
    if r >= limit: break
  job.checksum = checksum
  job.best = best

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 7
# Each top-level rotation covers (n-1)! permutations, even for n >= 3.
let blocks = if n < 3: 1 else: n
var jobs = newSeq[Job](blocks)
var workers = newSeq[Thread[ptr Job]](blocks)
for i in 0..<blocks:
  jobs[i] = Job(n: n, rotation: i)
  createThread(workers[i], run, addr jobs[i])
var checksum, best: int
for i in 0..<blocks:
  joinThread(workers[i])
  checksum += jobs[i].checksum
  best = max(best, jobs[i].best)
echo checksum
echo "Pfannkuchen(", n, ") = ", best
