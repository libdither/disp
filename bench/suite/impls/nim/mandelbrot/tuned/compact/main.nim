import std/[complex, os, strutils]

let n = parseInt((commandLineParams() & "200")[0])
let step = 2 / n
echo "P4\n", n, " ", n
for y in 0..<n:
  var bits = 0
  for x in 0..<n:
    let c = complex(x.float * step - 1.5, y.float * step - 1)
    var z = c
    for i in 1..50:
      if z.abs2 > 4: break
      if i == 50: bits += 128 shr (x mod 8)
      z = z * z + c
    if x mod 8 == 7 or x == n - 1:
      stdout.write char(bits)
      bits = 0
