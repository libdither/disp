package main

import (
	"fmt"
	"os"
	"strconv"
)

func argument() int {
	if len(os.Args) < 2 {
		return 64
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil || n <= 0 {
		panic("expected positive N")
	}
	return n
}

var k = [64]uint32{
	0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5,
	0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
	0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3,
	0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
	0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc,
	0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
	0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
	0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
	0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
	0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
	0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3,
	0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
	0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5,
	0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
	0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208,
	0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
}

func ror(x uint32, n uint) uint32 { return x>>n | x<<(32-n) }
func main() {
	n := argument()
	digest := [8]uint32{0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19}
	state := uint32(0x12345678)
	for block := 0; block <= n*16; block++ {
		var w [64]uint32
		if block == n*16 {
			length := uint64(n) * 8192
			w[0] = 0x80000000
			w[14] = uint32(length >> 32)
			w[15] = uint32(length)
		} else {
			for i := 0; i < 16; i++ {
				state = state*1664525 + 1013904223
				w[i] = state
			}
		}
		for i := 16; i < 64; i++ {
			x, y := w[i-15], w[i-2]
			s0 := ror(x, 7) ^ ror(x, 18) ^ (x >> 3)
			s1 := ror(y, 17) ^ ror(y, 19) ^ (y >> 10)
			w[i] = w[i-16] + s0 + w[i-7] + s1
		}
		a, b, c, d, e, f, g, h := digest[0], digest[1], digest[2], digest[3], digest[4], digest[5], digest[6], digest[7]
		for i, word := range w {
			s1 := ror(e, 6) ^ ror(e, 11) ^ ror(e, 25)
			t1 := h + s1 + ((e & f) ^ (^e & g)) + k[i] + word
			s0 := ror(a, 2) ^ ror(a, 13) ^ ror(a, 22)
			t2 := s0 + ((a & b) ^ (a & c) ^ (b & c))
			a, b, c, d, e, f, g, h = t1+t2, a, b, c, d+t1, e, f, g
		}
		for i, v := range [8]uint32{a, b, c, d, e, f, g, h} {
			digest[i] += v
		}
	}
	for _, v := range digest {
		fmt.Printf("%08x", v)
	}
	fmt.Println()
}
