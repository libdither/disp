import std/[math, os, strutils]

const solarMass = 4.0 * PI * PI
const daysPerYear = 365.24
var bodies = [
  [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, solarMass],
  [
    4.84143144246472090e00,
    -1.16032004402742839e00,
    -1.03622044471123109e-01,
    1.66007664274403694e-03 * daysPerYear,
    7.69901118419740425e-03 * daysPerYear,
    -6.90460016972063023e-05 * daysPerYear,
    9.54791938424326609e-04 * solarMass,
  ],
  [
    8.34336671824457987e00,
    4.12479856412430479e00,
    -4.03523417114321381e-01,
    -2.76742510726862411e-03 * daysPerYear,
    4.99852801234917238e-03 * daysPerYear,
    2.30417297573763929e-05 * daysPerYear,
    2.85885980666130812e-04 * solarMass,
  ],
  [
    1.28943695621391310e01,
    -1.51111514016986312e01,
    -2.23307578892655734e-01,
    2.96460137564761618e-03 * daysPerYear,
    2.37847173959480950e-03 * daysPerYear,
    -2.96589568540237556e-05 * daysPerYear,
    4.36624404335156298e-05 * solarMass,
  ],
  [
    1.53796971148509165e01,
    -2.59193146099879641e01,
    1.79258772950371181e-01,
    2.68067772490389322e-03 * daysPerYear,
    1.62824170038242295e-03 * daysPerYear,
    -9.51592254519715870e-05 * daysPerYear,
    5.15138902046611451e-05 * solarMass,
  ],
]

proc distanceSquared(a, b: array[7, float]): float =
  let dx = a[0] - b[0]
  let dy = a[1] - b[1]
  let dz = a[2] - b[2]
  dx * dx + dy * dy + dz * dz

proc energy(): float =
  for i, a in bodies:
    result += 0.5 * a[6] * (a[3] * a[3] + a[4] * a[4] + a[5] * a[5])
    for j in i + 1 ..< bodies.len:
      let b = bodies[j]
      result -= a[6] * b[6] / sqrt(distanceSquared(a, b))

proc advance(dt: float) =
  for i in 0 ..< bodies.len:
    for j in i + 1 ..< bodies.len:
      let d2 = distanceSquared(bodies[i], bodies[j])
      let mag = dt / (d2 * sqrt(d2))
      for k in 0 ..< 3:
        let delta = bodies[i][k] - bodies[j][k]
        bodies[i][k + 3] -= delta * bodies[j][6] * mag
        bodies[j][k + 3] += delta * bodies[i][6] * mag
  for body in bodies.mitems:
    for k in 0 ..< 3:
      body[k] += dt * body[k + 3]

for k in 0 ..< 3:
  var momentum = 0.0
  for body in bodies:
    momentum += body[k + 3] * body[6]
  bodies[0][k + 3] = -momentum / solarMass
let steps = if paramCount() > 0: parseInt(paramStr(1)) else: 1000
echo formatFloat(energy(), ffDecimal, 9)
for _ in 0 ..< steps:
  advance(0.01)
echo formatFloat(energy(), ffDecimal, 9)
