package main

import "core:fmt"
import "core:os"
import "core:simd"
import "core:strconv"
import "core:thread"

V4 :: #simd[4]f64

mandel8 :: #force_inline proc(cr_arr: []f64, off: int, ci_s: f64) -> u8 {
	#no_bounds_check {
		cr0 := V4{cr_arr[off], cr_arr[off + 1], cr_arr[off + 2], cr_arr[off + 3]}
		cr1 := V4{cr_arr[off + 4], cr_arr[off + 5], cr_arr[off + 6], cr_arr[off + 7]}
		ci := V4(ci_s)
		four := V4(4.0)
		zr0, zi0 := cr0, ci
		zr1, zi1 := cr1, ci
		tr0, ti0 := zr0 * zr0, zi0 * zi0
		tr1, ti1 := zr1 * zr1, zi1 * zi1

		for _ in 0 ..< 7 {
			if simd.reduce_or(simd.lanes_le(tr0 + ti0, four) | simd.lanes_le(tr1 + ti1, four)) == 0 {
				return 0
			}
			#unroll for _ in 0 ..< 7 {
				zi0 = (zr0 + zr0) * zi0 + ci
				zr0 = tr0 - ti0 + cr0
				tr0 = zr0 * zr0
				ti0 = zi0 * zi0

				zi1 = (zr1 + zr1) * zi1 + ci
				zr1 = tr1 - ti1 + cr1
				tr1 = zr1 * zr1
				ti1 = zi1 * zi1
			}
		}

		m0 := simd.to_array(simd.lanes_le(tr0 + ti0, four))
		m1 := simd.to_array(simd.lanes_le(tr1 + ti1, four))
		b: u8
		if m0[0] != 0 { b |= 0x80 }
		if m0[1] != 0 { b |= 0x40 }
		if m0[2] != 0 { b |= 0x20 }
		if m0[3] != 0 { b |= 0x10 }
		if m1[0] != 0 { b |= 0x08 }
		if m1[1] != 0 { b |= 0x04 }
		if m1[2] != 0 { b |= 0x02 }
		if m1[3] != 0 { b |= 0x01 }
		return b
	}
}

Job :: struct {
	img:       []u8,
	cr_table:  []f64,
	n:         int,
	row_bytes: int,
	inv_n:     f64,
	y0, y1:    int,
}

render :: proc(j: ^Job) {
	#no_bounds_check {
		full_bytes := j.n / 8
		rem_bits := j.n % 8
		mask := rem_bits == 0 ? u8(0xFF) : u8(0xFF) << uint(8 - rem_bits)
		for y in j.y0 ..< j.y1 {
			ci := f64(y) * j.inv_n - 1.0
			row := j.img[y * j.row_bytes:]
			for bx in 0 ..< full_bytes {
				row[bx] = mandel8(j.cr_table, bx * 8, ci)
			}
			if rem_bits > 0 {
				row[full_bytes] = mandel8(j.cr_table, full_bytes * 8, ci) & mask
			}
		}
	}
}

main :: proc() {
	n := 200
	if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
	inv_n := 2.0 / f64(n)
	row_bytes := (n + 7) / 8
	padded_n := row_bytes * 8

	cr_table := make([]f64, padded_n)
	defer delete(cr_table)
	for x in 0 ..< n { cr_table[x] = f64(x) * inv_n - 1.5 }
	for x in n ..< padded_n { cr_table[x] = 4.0 }

	hdr_buf: [64]u8
	hdr := fmt.bprintf(hdr_buf[:], "P4\n%d %d\n", n, n)
	total := make([]u8, len(hdr) + n * row_bytes)
	defer delete(total)
	copy(total[:len(hdr)], hdr)
	pixels := total[len(hdr):]

	cpus := clamp(os.get_processor_core_count(), 1, 16)
	if n >= 64 && cpus > 1 {
		nt := min(cpus, n / 16)
		jobs: [16]Job
		threads: [16]^thread.Thread
		for t in 0 ..< nt {
			y0 := (n * t) / nt
			y1 := (n * (t + 1)) / nt
			jobs[t] = Job{pixels, cr_table, n, row_bytes, inv_n, y0, y1}
			if t + 1 < nt {
				threads[t] = thread.create_and_start_with_poly_data(&jobs[t], render)
			}
		}
		render(&jobs[nt - 1])
		for t in 0 ..< nt - 1 {
			thread.join(threads[t])
			thread.destroy(threads[t])
		}
	} else {
		j := Job{pixels, cr_table, n, row_bytes, inv_n, 0, n}
		render(&j)
	}
	os.write(os.stdout, total)
}
