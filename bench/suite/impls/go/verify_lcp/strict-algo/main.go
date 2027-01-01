package main

import (
	"fmt"
	"os"
	"strconv"
)

func sortBy(order, out, rank []int, shift, classes int) {
	counts := make([]int, classes+1)
	for _, i := range order {
		counts[rank[i+shift]]++
	}
	start := 0
	for k, size := range counts {
		counts[k] = start
		start += size
	}
	for _, i := range order {
		key := rank[i+shift]
		out[counts[key]] = i
		counts[key]++
	}
}

func main() {
	n := 256
	if len(os.Args) > 1 {
		n, _ = strconv.Atoi(os.Args[1])
	}
	text := make([]int, 2*n+1)
	sa, tmp := make([]int, n), make([]int, n)
	state := uint32(42)
	for i := range sa {
		state = 1664525*state + 1013904223
		text[i] = 1 + int(state>>30)
		sa[i] = i
	}
	rank, classes := text, 4
	for span := 1; ; span *= 2 {
		sortBy(sa, tmp, rank, span, classes)
		sortBy(tmp, sa, rank, 0, classes)
		next := make([]int, len(text))
		classes = 0
		prev := 0
		for r, i := range sa {
			if r == 0 || rank[i] != rank[prev] || rank[i+span] != rank[prev+span] {
				classes++
			}
			next[i] = classes
			prev = i
		}
		rank = next
		if classes == n {
			break
		}
	}
	lcp := make([]int, n)
	k := 0
	for i := range sa {
		r := rank[i] - 1
		if r == 0 {
			k = 0
			continue
		}
		j := sa[r-1]
		for text[i+k] == text[j+k] {
			k++
		}
		lcp[r] = k
		if k > 0 {
			k--
		}
	}
	var hash, total int64
	longest := 0
	for r, i := range sa {
		k := lcp[r]
		if rank[i] != r+1 || (r == 0 && k != 0) {
			panic("invalid rank")
		}
		if r > 0 {
			j := sa[r-1]
			if text[j] > text[i] || (text[j] == text[i] && rank[j+1] >= rank[i+1]) {
				panic("invalid suffix order")
			}
			if j+k > n || i+k > n || text[j+k] >= text[i+k] {
				panic("invalid LCP")
			}
		}
		hash = (hash*257 + int64(i) + 1) % 1000000007
		total += int64(k)
		if k > longest {
			longest = k
		}
	}
	fmt.Println(hash, total, longest)
}
