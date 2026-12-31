package main

import "core:fmt"
import "core:os"

main :: proc() {
	n := 7
	if len(os.args) > 1 {
		n = 0
		for c in os.args[1] { n = n * 10 + int(c - '0') }
	}
	p, w, c: [32]int
	for i in 0 ..< n { p[i], c[i] = i, i + 1 }
	sum, best, sign := 0, 0, 1
	for {
		w = p
		f := 0
		for ; w[0] != 0; f += 1 {
			for i, j := 0, w[0]; i < j; i, j = i + 1, j - 1 { w[i], w[j] = w[j], w[i] }
		}
		sum += sign * f; sign = -sign; best = max(best, f)
		r := 1
		for ; r < n; r += 1 {
			t := p[0]
			copy(p[:r], p[1:r + 1])
			p[r] = t
			c[r] -= 1
			if c[r] > 0 { break }
			c[r] = r + 1
		}
		if r == n { break }
	}
	fmt.printf("%d\nPfannkuchen(%d) = %d\n", sum, n, best)
}
