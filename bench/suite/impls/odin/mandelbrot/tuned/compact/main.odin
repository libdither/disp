package main

import "core:fmt"
import "core:os"

main :: proc() {
	n := 200
	if len(os.args) > 1 { n = 0; for c in os.args[1] { n = n * 10 + int(c - '0') } }
	inv := 2.0 / f64(n)
	fmt.printf("P4\n%d %d\n", n, n)
	for y in 0 ..< n {
		ci, b := f64(y) * inv - 1, u8(0)
		for x in 0 ..< n {
			cr := f64(x) * inv - 1.5
			zr, zi, k := cr, ci, 0
			for ; k < 50 && zr * zr + zi * zi <= 4; k += 1 {
				zr, zi = zr * zr - zi * zi + cr, 2 * zr * zi + ci
			}
			if k == 50 { b |= 128 >> uint(x % 8) }
			if x % 8 == 7 || x + 1 == n { os.write(os.stdout, {b}); b = 0 }
		}
	}
}
