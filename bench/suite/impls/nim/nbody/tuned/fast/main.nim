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

proc energy(): float =
  for i, a in bodies:
    result += 0.5 * a[6] * (a[3]^2 + a[4]^2 + a[5]^2)
    for j in i+1..4:
      let b = bodies[j]
      let dx = a[0] - b[0]
      let dy = a[1] - b[1]
      let dz = a[2] - b[2]
      result -= a[6] * b[6] / sqrt(dx * dx + dy * dy + dz * dz)

template interact(a, b: untyped) =
  block:
    let dx = a[0] - b[0]
    let dy = a[1] - b[1]
    let dz = a[2] - b[2]
    let d2 = dx * dx + dy * dy + dz * dz
    let mag = 0.01 / (d2 * sqrt(d2))
    a[3] -= dx * b[6] * mag
    a[4] -= dy * b[6] * mag
    a[5] -= dz * b[6] * mag
    b[3] += dx * a[6] * mag
    b[4] += dy * a[6] * mag
    b[5] += dz * a[6] * mag

proc advance(steps: int) =
  var state = bodies
  for _ in 1..steps:
    interact(state[0], state[1])
    interact(state[0], state[2])
    interact(state[0], state[3])
    interact(state[0], state[4])
    interact(state[1], state[2])
    interact(state[1], state[3])
    interact(state[1], state[4])
    interact(state[2], state[3])
    interact(state[2], state[4])
    interact(state[3], state[4])
    for b in state.mitems:
      for k in 0..2: b[k] += 0.01 * b[k+3]
  bodies = state

echo formatFloat(energy(), ffDecimal, 9)
advance(if paramCount() > 0: parseInt(paramStr(1)) else: 1000)
echo formatFloat(energy(), ffDecimal, 9)
