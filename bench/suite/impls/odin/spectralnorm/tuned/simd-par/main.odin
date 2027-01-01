package main

import "core:fmt"
import "core:math"
import "core:os"
import "core:simd"
import "core:strconv"
import "core:thread"

V2 :: #simd[2]f64

Job :: struct {
	u:      []f64,
	out:    []f64,
	lo, hi: int,
	trans:  bool,
}

mul_range :: proc(j: ^Job) {
	#no_bounds_check {
		u := j.u
		out := j.out
		n := len(u)
		n2 := n &~ 1
		if j.trans {
			for i in j.lo ..< j.hi {
				acc := V2{0, 0}
				d := i64(i) * (i64(i) + 1) / 2 + 1
				step := i64(i) + 2
				for col := 0; col < n2; col += 2 {
					d0 := d; d += step; step += 1
					d1 := d; d += step; step += 1
					acc += V2{u[col], u[col + 1]} / V2{f64(d0), f64(d1)}
				}
				a := simd.to_array(acc)
				sum := a[0] + a[1]
				if n2 < n { sum += u[n2] / f64(d) }
				out[i] = sum
			}
		} else {
			for i in j.lo ..< j.hi {
				acc := V2{0, 0}
				d := i64(i) * (i64(i) + 1) / 2 + i64(i) + 1
				step := i64(i) + 1
				for col := 0; col < n2; col += 2 {
					d0 := d; d += step; step += 1
					d1 := d; d += step; step += 1
					acc += V2{u[col], u[col + 1]} / V2{f64(d0), f64(d1)}
				}
				a := simd.to_array(acc)
				sum := a[0] + a[1]
				if n2 < n { sum += u[n2] / f64(d) }
				out[i] = sum
			}
		}
	}
}

mul_par :: proc(u, out: []f64, trans: bool, nt: int) {
	n := len(u)
	if nt <= 1 {
		j := Job{u, out, 0, n, trans}
		mul_range(&j)
		return
	}
	jobs: [16]Job
	threads: [16]^thread.Thread
	for t in 0 ..< nt {
		lo := (n * t) / nt
		hi := (n * (t + 1)) / nt
		jobs[t] = Job{u, out, lo, hi, trans}
		if t + 1 < nt {
			threads[t] = thread.create_and_start_with_poly_data(&jobs[t], mul_range)
		}
	}
	mul_range(&jobs[nt - 1])
	for t in 0 ..< nt - 1 {
		thread.join(threads[t])
		thread.destroy(threads[t])
	}
}

main :: proc() {
	n := 100
	if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
	u, v, tmp := make([]f64, n), make([]f64, n), make([]f64, n)
	defer { delete(u); delete(v); delete(tmp) }
	for &x in u { x = 1.0 }

	cpus := clamp(os.get_processor_core_count(), 1, 16)
	nt := n >= 256 ? min(cpus, n / 64) : 1
	for _ in 0 ..< 10 {
		mul_par(u, tmp, false, nt)
		mul_par(tmp, v, true, nt)
		mul_par(v, tmp, false, nt)
		mul_par(tmp, u, true, nt)
	}
	uv, vv := 0.0, 0.0
	for i in 0 ..< n {
		uv += u[i] * v[i]
		vv += v[i] * v[i]
	}
	fmt.printf("%.9f\n", math.sqrt(uv / vv))
}
