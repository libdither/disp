package main

import "core:fmt"
import "core:os"

N :: struct { l, r: ^N }

mk :: proc(d: int) -> ^N {
	p := new(N)
	if d > 0 { p.l, p.r = mk(d - 1), mk(d - 1) }
	return p
}

chk :: proc(p: ^N) -> (c: i64) {
	c = p.l == nil ? 1 : 1 + chk(p.l) + chk(p.r)
	free(p)
	return
}

main :: proc() {
	n := 10
	if len(os.args) > 1 {
		n = 0
		for c in os.args[1] { n = n * 10 + int(c - '0') }
	}
	n = max(n, 6)
	fmt.printf("stretch tree of depth %d\t check: %d\n", n + 1, chk(mk(n + 1)))
	long := mk(n)
	for d := 4; d <= n; d += 2 {
		it := i64(1) << uint(n - d + 4)
		s: i64
		for _ in 0 ..< it { s += chk(mk(d)) }
		fmt.printf("%d\t trees of depth %d\t check: %d\n", it, d, s)
	}
	fmt.printf("long lived tree of depth %d\t check: %d\n", n, chk(long))
}
