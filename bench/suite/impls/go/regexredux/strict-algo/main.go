package main

import (
	"bufio"
	"bytes"
	"fmt"
	"io"
	"os"
)

var variantNames = [9]string{
	"agggtaaa|tttaccct",
	"[cgt]gggtaaa|tttaccc[acg]",
	"a[act]ggtaaa|tttacc[agt]t",
	"ag[act]gtaaa|tttac[agt]ct",
	"agg[act]taaa|ttta[agt]cct",
	"aggg[acg]aaa|ttt[cgt]ccct",
	"agggt[cgt]aa|tt[acg]accct",
	"agggta[cgt]a|t[acg]taccct",
	"agggtaa[cgt]|[acg]ttaccct",
}

func encode8(b [8]uint32) uint32 {
	return (b[0] << 14) | (b[1] << 12) | (b[2] << 10) | (b[3] << 8) |
		(b[4] << 6) | (b[5] << 4) | (b[6] << 2) | b[7]
}

func buildVariantLUT() [65536]int8 {
	var lut [65536]int8
	for i := range lut {
		lut[i] = -1
	}
	// a=0, c=1, g=2, t=3
	fwd := [8]uint32{0, 2, 2, 2, 3, 0, 0, 0} // agggtaaa
	rev := [8]uint32{3, 3, 3, 0, 1, 1, 1, 3} // tttaccct

	lut[encode8(fwd)] = 0
	lut[encode8(rev)] = 0

	for pos := 0; pos < 8; pos++ {
		for alt := uint32(0); alt < 4; alt++ {
			if alt != fwd[pos] {
				m := fwd
				m[pos] = alt
				lut[encode8(m)] = int8(pos + 1)
			}
			if alt != rev[pos] {
				m := rev
				m[pos] = alt
				lut[encode8(m)] = int8(8 - pos)
			}
		}
	}
	return lut
}

func stripHeadersAndNewlines(raw []byte) []byte {
	dst := make([]byte, 0, len(raw))
	i := 0
	for i < len(raw) {
		if raw[i] == '>' {
			j := bytes.IndexByte(raw[i:], '\n')
			if j >= 0 {
				i += j + 1
				continue
			}
		}
		if raw[i] == '\n' {
			i++
			continue
		}
		dst = append(dst, raw[i])
		i++
	}
	return dst
}

func countVariants(seq []byte) [9]int {
	var baseCode [256]uint8
	for i := range baseCode {
		baseCode[i] = 4
	}
	baseCode['a'], baseCode['A'] = 0, 0
	baseCode['c'], baseCode['C'] = 1, 1
	baseCode['g'], baseCode['G'] = 2, 2
	baseCode['t'], baseCode['T'] = 3, 3

	lut := buildVariantLUT()
	var counts [9]int
	var lastEnd [9]int
	var win uint32
	valid := 0

	for i, b := range seq {
		c := baseCode[b]
		if c < 4 {
			win = ((win << 2) | uint32(c)) & 0xFFFF
			valid++
			if valid >= 8 {
				if p := lut[win]; p >= 0 {
					start := i - 7
					if start >= lastEnd[p] {
						counts[p]++
						lastEnd[p] = i + 1
					}
				}
			}
		} else {
			valid = 0
		}
	}
	return counts
}

// Pass 1: tHa[Nt] -> <4>
func subPass1(src, dst []byte) []byte {
	dst = dst[:0]
	n := len(src)
	i := 0
	for i < n {
		if i+3 < n && src[i] == 't' && src[i+1] == 'H' && src[i+2] == 'a' && (src[i+3] == 'N' || src[i+3] == 't') {
			dst = append(dst, '<', '4', '>')
			i += 4
		} else {
			dst = append(dst, src[i])
			i++
		}
	}
	return dst
}

// Pass 2: aND|caN|Ha[DS]|WaS -> <3>
func subPass2(src, dst []byte) []byte {
	dst = dst[:0]
	n := len(src)
	i := 0
	for i < n {
		if i+2 < n {
			b0, b1, b2 := src[i], src[i+1], src[i+2]
			if (b0 == 'a' && b1 == 'N' && b2 == 'D') ||
				(b0 == 'c' && b1 == 'a' && b2 == 'N') ||
				(b0 == 'H' && b1 == 'a' && (b2 == 'D' || b2 == 'S')) ||
				(b0 == 'W' && b1 == 'a' && b2 == 'S') {
				dst = append(dst, '<', '3', '>')
				i += 3
				continue
			}
		}
		dst = append(dst, src[i])
		i++
	}
	return dst
}

// Pass 3: a[NSt]|BY -> <2>
func subPass3(src, dst []byte) []byte {
	dst = dst[:0]
	n := len(src)
	i := 0
	for i < n {
		if i+1 < n {
			b0, b1 := src[i], src[i+1]
			if (b0 == 'a' && (b1 == 'N' || b1 == 'S' || b1 == 't')) ||
				(b0 == 'B' && b1 == 'Y') {
				dst = append(dst, '<', '2', '>')
				i += 2
				continue
			}
		}
		dst = append(dst, src[i])
		i++
	}
	return dst
}

// Pass 4: <[^>]*> -> |
func subPass4(src, dst []byte) []byte {
	dst = dst[:0]
	i := 0
	n := len(src)
	for i < n {
		rel := bytes.IndexByte(src[i:], '<')
		if rel < 0 {
			dst = append(dst, src[i:]...)
			break
		}
		dst = append(dst, src[i:i+rel]...)
		i += rel
		end := bytes.IndexByte(src[i+1:], '>')
		if end < 0 {
			dst = append(dst, src[i:]...)
			break
		}
		dst = append(dst, '|')
		i += end + 2
	}
	return dst
}

// Pass 5: \|[^|][^|]*\| -> -
func subPass5(src, dst []byte) []byte {
	dst = dst[:0]
	i := 0
	n := len(src)
	for i < n {
		rel := bytes.IndexByte(src[i:], '|')
		if rel < 0 {
			dst = append(dst, src[i:]...)
			break
		}
		dst = append(dst, src[i:i+rel]...)
		i += rel
		if i+2 < n && src[i+1] != '|' {
			end := bytes.IndexByte(src[i+2:], '|')
			if end >= 0 {
				dst = append(dst, '-')
				i += end + 3
				continue
			}
			dst = append(dst, src[i:]...)
			break
		}
		dst = append(dst, '|')
		i++
	}
	return dst
}

func main() {
	raw, err := io.ReadAll(os.Stdin)
	if err != nil {
		os.Exit(1)
	}
	ilen := len(raw)
	stripped := stripHeadersAndNewlines(raw)
	clen := len(stripped)

	counts := countVariants(stripped)

	bufA := make([]byte, 0, len(stripped)+len(stripped)/8)
	bufB := make([]byte, 0, len(stripped)+len(stripped)/8)

	bufA = subPass1(stripped, bufA)
	bufB = subPass2(bufA, bufB)
	bufA = subPass3(bufB, bufA)
	bufB = subPass4(bufA, bufB)
	bufA = subPass5(bufB, bufA)
	flen := len(bufA)

	w := bufio.NewWriter(os.Stdout)
	defer w.Flush()

	for i, name := range variantNames {
		fmt.Fprintf(w, "%s %d\n", name, counts[i])
	}
	fmt.Fprintf(w, "\n%d\n%d\n%d\n", ilen, clen, flen)
}
