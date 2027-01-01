import std/[os, strutils]

type Stripe = object
  first, stride, n, width: int
  data: ptr UncheckedArray[byte]

proc render(job: Stripe) {.thread.} =
  let scale = 2 / job.n
  var xs = newSeq[float](job.n)
  for x in 0..<job.n: xs[x] = x.float * scale - 1.5
  for y in countup(job.first, job.n - 1, job.stride):
    let ci = y.float * scale - 1
    let start = y * job.width
    for x, cr in xs:
      var zr = cr
      var zi = ci
      for i in 1..50:
        let tr = zr * zr
        let ti = zi * zi
        if tr + ti > 4: break
        if i == 50:
          let index = start + x div 8
          job.data[index] = job.data[index] or (128'u8 shr (x mod 8))
          break
        zi = (zr + zr) * zi + ci
        zr = tr - ti + cr

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 200
let width = (n + 7) div 8
var image = newString(n * width)
var workers = newSeq[Thread[Stripe]](min(n, 6))
let pixels = cast[ptr UncheckedArray[byte]](addr image[0])
for i in 0..<workers.len:
  createThread(workers[i], render, Stripe(first: i, stride: workers.len,
    n: n, width: width, data: pixels))
for worker in workers.mitems: joinThread(worker)
echo "P4\n", n, " ", n
stdout.write(image)
