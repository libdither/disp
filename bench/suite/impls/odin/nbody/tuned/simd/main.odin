package main

import "core:fmt"
import "core:math"
import "core:os"
import "core:simd"
import "core:strconv"

V4 :: #simd[4]f64
V2 :: #simd[2]f64

PAIRS :: [10][2]int{
	{0, 1}, {0, 2}, {0, 3}, {0, 4},
	{1, 2}, {1, 3}, {1, 4},
	{2, 3}, {2, 4},
	{3, 4},
}

dot3 :: #force_inline proc(v: V4) -> f64 {
	a := simd.to_array(v * v)
	return a[0] + a[1] + a[2]
}

energy :: proc(pos, vel: ^[5]V4, mass: ^[5]f64) -> f64 {
	e := 0.0
	for i in 0 ..< 5 {
		e += 0.5 * mass[i] * dot3(vel[i])
		for j in i + 1 ..< 5 {
			e -= (mass[i] * mass[j]) / math.sqrt(dot3(pos[i] - pos[j]))
		}
	}
	return e
}

advance :: proc(pos, vel: ^[5]V4, mass: ^[5]f64, n: int) {
	#no_bounds_check {
		p := pos^
		v := vel^
		m := mass^
		dt4 := V4(0.01)
		dt2 := V2(0.01)
		mv: [5]V4
		for i in 0 ..< 5 { mv[i] = V4(m[i]) }
		pairs := PAIRS

		for _ in 0 ..< n {
			diffs: [10]V4
			dsq: [10]f64
			#unroll for k in 0 ..< 10 {
				a := pairs[k][0]
				b := pairs[k][1]
				d := p[a] - p[b]
				diffs[k] = d
				dsq[k] = dot3(d)
			}
			#unroll for g in 0 ..< 5 {
				k0 := g * 2
				k1 := k0 + 1
				d2 := V2{dsq[k0], dsq[k1]}
				mag := simd.to_array(dt2 / (d2 * simd.sqrt(d2)))

				a0, b0 := pairs[k0][0], pairs[k0][1]
				m0 := V4(mag[0])
				v[a0] -= (diffs[k0] * mv[b0]) * m0
				v[b0] += (diffs[k0] * mv[a0]) * m0

				a1, b1 := pairs[k1][0], pairs[k1][1]
				m1 := V4(mag[1])
				v[a1] -= (diffs[k1] * mv[b1]) * m1
				v[b1] += (diffs[k1] * mv[a1]) * m1
			}
			#unroll for i in 0 ..< 5 {
				p[i] += dt4 * v[i]
			}
		}
		pos^ = p
		vel^ = v
	}
}

main :: proc() {
	n := 1000
	if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
	pos := [5]V4{
		{0, 0, 0, 0},
		{4.841431442464721, -1.1603200440274284, -0.10362204447112311, 0},
		{8.34336671824458, 4.124798564124305, -0.4035234171143214, 0},
		{12.894369562139131, -15.111151401698631, -0.22330757889265573, 0},
		{15.379697114850917, -25.919314609987964, 0.17925877295037118, 0},
	}
	vel := [5]V4{
		{0, 0, 0, 0},
		{0.606326392995832, 2.81198684491626, -0.02521836165988763, 0},
		{-1.0107743461787924, 1.8256623712304119, 0.008415761376584154, 0},
		{1.0827910064415354, 0.8687130181696082, -0.010832637401363636, 0},
		{0.979090732243898, 0.5946989986476762, -0.034755955504078104, 0},
	}
	mass := [5]f64{39.47841760435743, 0.03769367487038949, 0.011286326131968767, 0.0017237240570597112, 0.0020336868699246304}
	mom: V4
	for i in 1 ..< 5 { mom += vel[i] * V4(mass[i]) }
	vel[0] = -mom / V4(mass[0])

	e0 := energy(&pos, &vel, &mass)
	advance(&pos, &vel, &mass, n)
	fmt.printf("%.9f\n%.9f\n", e0, energy(&pos, &vel, &mass))
}
