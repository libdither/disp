package main

import "core:fmt"
import "core:math"
import "core:os"
import "core:strconv"

mul :: proc(dst, src: []f64, transpose: bool) {
    for i in 0..<len(dst) {
        sum := 0.0
        for x, j in src {
            k := i64(i) + i64(j)
            denom := k*(k+1)/2 + i64(transpose ? j : i) + 1
            sum += (1.0 / f64(denom)) * x
        }
        dst[i] = sum
    }
}

main :: proc() {
    n := 100
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    u, v, t := make([]f64, n), make([]f64, n), make([]f64, n)
    defer delete(u)
    defer delete(v)
    defer delete(t)
    for &x in u { x = 1 }
    for _ in 0..<10 {
        mul(t, u, false)
        mul(v, t, true)
        mul(t, v, false)
        mul(u, t, true)
    }
    uv, vv := 0.0, 0.0
    for x, i in v {
        uv += u[i]*x
        vv += x*x
    }
    fmt.printf("%.9f\n", math.sqrt(uv/vv))
}
