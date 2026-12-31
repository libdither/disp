package main

import "core:fmt"
import "core:math"
import "core:os"

mul :: proc(dst, src: []f64, tr: bool) {
	for i in 0 ..< len(dst) {
		s := 0.0
		for x, j in src {
			k := i64(i + j)
			s += x / f64(k * (k + 1) / 2 + i64(tr ? j : i) + 1)
		}
		dst[i] = s
	}
}

main :: proc() {
	n := 100
	if len(os.args) > 1 {
		n = 0
		for c in os.args[1] { n = n * 10 + int(c - '0') }
	}
	u, v, t := make([]f64, n), make([]f64, n), make([]f64, n)
	defer { delete(u); delete(v); delete(t) }
	for &x in u { x = 1 }
	for _ in 0 ..< 10 {
		mul(t, u, false); mul(v, t, true)
		mul(t, v, false); mul(u, t, true)
	}
	uv, vv := 0.0, 0.0
	for x, i in v { uv += u[i] * x; vv += x * x }
	fmt.printf("%.9f\n", math.sqrt(uv / vv))
}
