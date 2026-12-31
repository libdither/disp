import std/[os, strutils]

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 200
let invN = 2.0 / float(n)
echo "P4\n", n, " ", n
for y in 0 ..< n:
  let ci = float(y) * invN - 1.0
  var row = newString((n + 7) div 8)
  for x in 0 ..< n:
    let cr = float(x) * invN - 1.5
    var zr = cr
    var zi = ci
    var inside = true
    for _ in 0 ..< 50:
      let tr = zr * zr
      let ti = zi * zi
      if tr + ti > 4.0:
        inside = false
        break
      zi = (zr + zr) * zi + ci
      zr = tr - ti + cr
    if inside:
      row[x div 8] = char(ord(row[x div 8]) or (128 shr (x mod 8)))
  stdout.write(row)
