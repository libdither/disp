package main

import "core:fmt"
import "core:os"
import "core:strconv"
import "core:thread"

Chunk :: struct {
	n:         int,
	start_idx: u64,
	end_idx:   u64,
	fact:      ^[21]u64,
	checksum:  i64,
	max_flips: i64,
}

run_chunk :: proc(ch: ^Chunk) {
	#no_bounds_check {
		n := ch.n
		p, pp, cnt, tmp: [32]u8
		for i in 0 ..< n { p[i] = u8(i) }

		rem := ch.start_idx
		for k := n - 1; k >= 1; k -= 1 {
			d := int(rem / ch.fact[k])
			rem %= ch.fact[k]
			cnt[k] = u8(d)
			if d > 0 {
				m := k + 1
				for i in 0 ..< m { tmp[i] = p[(i + d) % m] }
				for i in 0 ..< m { p[i] = tmp[i] }
			}
		}

		checksum, max_flips: i64
		idx := ch.start_idx
		for {
			q0 := p[0]
			if q0 != 0 {
				flips: i64 = 1
				if p[q0] != 0 {
					for i in 0 ..< n { pp[i] = p[i] }
					q := int(q0)
					for {
						qq := int(pp[q])
						if qq == 0 { break }
						pp[q] = u8(q)
						if q >= 3 {
							lo, hi := 1, q - 1
							for lo < hi {
								pp[lo], pp[hi] = pp[hi], pp[lo]
								lo += 1
								hi -= 1
							}
						}
						q = qq
						flips += 1
					}
				}
				if flips > max_flips { max_flips = flips }
				if (idx & 1) == 0 { checksum += flips } else { checksum -= flips }
			}
			idx += 1
			if idx == ch.end_idx { break }

			if cnt[1] == 0 {
				p[0], p[1] = p[1], p[0]
				cnt[1] = 1
			} else {
				p[0], p[1] = p[1], p[0]
				cnt[1] = 0
				for i := 2; i < n; i += 1 {
					p0 := p[0]
					for j in 0 ..< i { p[j] = p[j + 1] }
					p[i] = p0
					cnt[i] += 1
					if int(cnt[i]) <= i { break }
					cnt[i] = 0
				}
			}
		}
		ch.checksum = checksum
		ch.max_flips = max_flips
	}
}

main :: proc() {
	n := 7
	if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
	checksum, max_flips: i64
	if n >= 2 {
		fact: [21]u64
		fact[0] = 1
		for i in 1 ..< min(n + 1, 21) { fact[i] = fact[i - 1] * u64(i) }
		total := fact[n]
		cpus := clamp(os.get_processor_core_count(), 1, 16)
		if n >= 8 && cpus > 1 {
			nt := min(cpus, n)
			chunks: [16]Chunk
			threads: [16]^thread.Thread
			for t in 0 ..< nt {
				lo := (total * u64(t)) / u64(nt)
				hi := (total * u64(t + 1)) / u64(nt)
				chunks[t] = Chunk{n = n, start_idx = lo, end_idx = hi, fact = &fact}
				if t + 1 < nt {
					threads[t] = thread.create_and_start_with_poly_data(&chunks[t], run_chunk)
				}
			}
			run_chunk(&chunks[nt - 1])
			for t in 0 ..< nt - 1 {
				thread.join(threads[t])
				thread.destroy(threads[t])
			}
			for t in 0 ..< nt {
				checksum += chunks[t].checksum
				if chunks[t].max_flips > max_flips { max_flips = chunks[t].max_flips }
			}
		} else {
			ch := Chunk{n = n, start_idx = 0, end_idx = total, fact = &fact}
			run_chunk(&ch)
			checksum, max_flips = ch.checksum, ch.max_flips
		}
	}
	fmt.printf("%d\nPfannkuchen(%d) = %d\n", checksum, n, max_flips)
}
