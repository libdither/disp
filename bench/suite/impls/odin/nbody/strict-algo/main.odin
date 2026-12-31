package main

import "core:fmt"
import "core:math"
import "core:os"
import "core:strconv"

Body :: struct { p, v: [3]f64, mass: f64 }

norm2 :: proc(x: [3]f64) -> f64 {
    return x[0]*x[0] + x[1]*x[1] + x[2]*x[2]
}

energy :: proc(b: []Body) -> f64 {
    e := 0.0
    for a, i in b {
        e += 0.5 * a.mass * norm2(a.v)
        for other in b[i+1:] {
            e -= a.mass * other.mass / math.sqrt(norm2(a.p-other.p))
        }
    }
    return e
}

main :: proc() {
    n := 1000
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    // Initial positions, velocities per year, and masses in solar units.
    b := [?]Body{
      {{0.0, 0.0, 0.0},
         {0.0, 0.0, 0.0}, 39.47841760435743},
      {{4.841431442464721, -1.1603200440274284, -0.10362204447112311},
         {0.606326392995832, 2.81198684491626, -0.02521836165988763}, 0.03769367487038949},
      {{8.34336671824458, 4.124798564124305, -0.4035234171143214},
         {-1.0107743461787924, 1.8256623712304119, 0.008415761376584154}, 0.011286326131968767},
      {{12.894369562139131, -15.111151401698631, -0.22330757889265573},
         {1.0827910064415354, 0.8687130181696082, -0.010832637401363636}, 0.0017237240570597112},
      {{15.379697114850917, -25.919314609987964, 0.17925877295037118},
         {0.979090732243898, 0.5946989986476762, -0.034755955504078104}, 0.0020336868699246304},
    }
    momentum: [3]f64
    for a in b { momentum += a.v * a.mass }
    b[0].v = -momentum / b[0].mass
    fmt.printf("%.9f\n", energy(b[:]))
    for _ in 0..<n {
        for &a, i in b {
            for &other in b[i+1:] {
                d := a.p - other.p
                d2 := norm2(d)
                mag := 0.01 / (d2 * math.sqrt(d2))
                a.v -= (d * other.mass) * mag
                other.v += (d * a.mass) * mag
            }
        }
        for &a in b { a.p += 0.01 * a.v }
    }
    fmt.printf("%.9f\n", energy(b[:]))
}
