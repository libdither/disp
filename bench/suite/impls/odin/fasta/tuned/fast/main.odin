package main

import "core:os"
import "core:strconv"

IM :: 139968
IA :: 3877
IC :: 29573

Writer :: struct {
	buf:  [65536]u8,
	used: int,
}

flush :: proc(w: ^Writer) {
	if w.used > 0 {
		os.write(os.stdout, w.buf[:w.used])
		w.used = 0
	}
}

write_str :: proc(w: ^Writer, s: string) {
	#no_bounds_check {
		if w.used + len(s) > len(w.buf) { flush(w) }
		copy(w.buf[w.used:], s)
		w.used += len(s)
	}
}

write_repeat :: proc(w: ^Writer, alu: string, count: int) {
	#no_bounds_check {
		ext: [512]u8
		copy(ext[:len(alu)], alu)
		copy(ext[len(alu):len(alu) + 60], alu[:60])
		pos, rem := 0, count
		for rem > 0 {
			m := min(60, rem)
			if w.used + m + 1 > len(w.buf) { flush(w) }
			copy(w.buf[w.used:w.used + m], ext[pos:pos + m])
			w.buf[w.used + m] = '\n'
			w.used += m + 1
			pos += m
			if pos >= len(alu) { pos -= len(alu) }
			rem -= m
		}
	}
}

build_lut :: proc(lut: []u8, letters: string, probs: []f64) {
	#no_bounds_check {
		cum := 0.0
		lo := 0
		for p, j in probs {
			cum += p
			hi := IM
			if j + 1 < len(probs) {
				hi = int(cum * f64(IM))
				for hi < IM && f64(hi) / f64(IM) < cum { hi += 1 }
				for hi > 0 && f64(hi - 1) / f64(IM) >= cum { hi -= 1 }
			}
			ch := letters[j]
			for s in lo ..< hi { lut[s] = ch }
			lo = hi
		}
	}
}

write_random :: proc(w: ^Writer, lut: []u8, count: int, seed: ^int) {
	#no_bounds_check {
		s := seed^
		rem := count
		for rem > 0 {
			m := min(60, rem)
			if w.used + m + 1 > len(w.buf) { flush(w) }
			base := w.used
			for i in 0 ..< m {
				s = (s * IA + IC) % IM
				w.buf[base + i] = lut[s]
			}
			w.buf[base + m] = '\n'
			w.used = base + m + 1
			rem -= m
		}
		seed^ = s
	}
}

main :: proc() {
	n := 1000
	if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
	alu := "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" +
		"TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" +
		"GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" +
		"AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" +
		"TCAAAAA"
	iub: [15]f64
	iub[0], iub[1], iub[2], iub[3] = 0.27, 0.12, 0.12, 0.27
	for i in 4 ..< 15 { iub[i] = 0.02 }
	hs := [4]f64{0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008}
	lut := make([]u8, IM)
	defer delete(lut)
	w: Writer
	seed := 42

	write_str(&w, ">ONE Homo sapiens alu\n")
	write_repeat(&w, alu, 2 * n)
	write_str(&w, ">TWO IUB ambiguity codes\n")
	build_lut(lut, "acgtBDHKMNRSVWY", iub[:])
	write_random(&w, lut, 3 * n, &seed)
	write_str(&w, ">THREE Homo sapiens frequency\n")
	build_lut(lut, "acgt", hs[:])
	write_random(&w, lut, 5 * n, &seed)
	flush(&w)
}
