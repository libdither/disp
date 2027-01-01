package main

import "core:fmt"
import "core:os"

main :: proc() {
	n := 1000
	if len(os.args) > 1 { n = 0; for c in os.args[1] { n = n * 10 + int(c - '0') } }
	alu := "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" +
		"TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" +
		"GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" +
		"AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" +
		"TCAAAAA"
	iub := [15]f64{0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02}
	hs := [4]f64{0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008}
	abc, seed := "acgtBDHKMNRSVWY", 42
	line: [60]u8
	lens := [3]int{2 * n, 3 * n, 5 * n}
	for h, part in ([?]string{">ONE Homo sapiens alu", ">TWO IUB ambiguity codes", ">THREE Homo sapiens frequency"}) {
		fmt.println(h)
		prob := part == 1 ? iub[:] : hs[:]
		for off := 0; off < lens[part]; off += 60 {
			m := min(60, lens[part] - off)
			for i in 0 ..< m {
				if part == 0 {
					line[i] = alu[(off + i) % len(alu)]
				} else {
					seed = (seed * 3877 + 29573) % 139968
					r, cum := f64(seed) / 139968.0, 0.0
					for p, j in prob {
						cum += p
						if r < cum { line[i] = abc[j]; break }
					}
				}
			}
			fmt.println(string(line[:m]))
		}
	}
}
