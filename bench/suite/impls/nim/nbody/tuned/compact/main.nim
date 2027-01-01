import std/[math, os, strutils]

const sun = 4 * PI * PI
const year = 365.24
var bodies = [
  [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, sun],
  [4.841431442464721, -1.1603200440274284, -0.10362204447112311,
    0.001660076642744037 * year, 0.007699011184197404 * year, -0.0000690460016972063 * year,
    0.0009547919384243266 * sun],
  [8.34336671824458, 4.124798564124305, -0.4035234171143214,
    -0.002767425107268624 * year, 0.004998528012349172 * year, 0.000023041729757376393 * year,
    0.0002858859806661308 * sun],
  [12.894369562139131, -15.111151401698631, -0.22330757889265573,
    0.002964601375647616 * year, 0.0023784717395948095 * year, -0.000029658956854023756 * year,
    0.00004366244043351563 * sun],
  [15.379697114850917, -25.919314609987964, 0.17925877295037118,
    0.0026806777249038932 * year, 0.001628241700382423 * year, -0.00009515922545197159 * year,
    0.000051513890204661145 * sun]
]
for k in 3..5:
  var p = 0.0
  for b in bodies: p += b[k] * b[6]
  bodies[0][k] = -p / sun

proc step(report = false) =
  var energy = 0.0
  for i, a in bodies.mpairs:
    if report: energy += 0.5 * a[6] * (a[3]^2 + a[4]^2 + a[5]^2)
    for j in i+1..4:
      template b: untyped = bodies[j]
      let d = (a[0]-b[0])^2 + (a[1]-b[1])^2 + (a[2]-b[2])^2
      if report:
        energy -= a[6] * b[6] / sqrt(d)
      else:
        let mag = 0.01 / (d * sqrt(d))
        for k in 0..2:
          let dx = a[k] - b[k]
          a[k+3] -= dx * b[6] * mag
          b[k+3] += dx * a[6] * mag
    if not report:
      for k in 0..2: a[k] += 0.01 * a[k+3]
  if report: echo formatFloat(energy, ffDecimal, 9)

step(true)
for _ in 1..parseInt((commandLineParams() & "1000")[0]): step()
step(true)
