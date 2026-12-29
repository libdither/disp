package main

import (
	"bufio"
	"os"
	"strconv"
)

type stage struct {
	prime uint32
	next  *stage
}

func main() {
	n := 100
	if len(os.Args) > 1 {
		if v, err := strconv.Atoi(os.Args[1]); err == nil {
			n = v
		}
	}
	if n <= 0 {
		return
	}

	out := bufio.NewWriterSize(os.Stdout, 16384)
	defer out.Flush()

	var head, tail *stage
	found := 0
	var cand uint32 = 2
	var buf [16]byte

	for found < n {
		passed := true
		for cur := head; cur != nil; cur = cur.next {
			if cand%cur.prime == 0 {
				passed = false
				break
			}
		}
		if passed {
			b := strconv.AppendUint(buf[:0], uint64(cand), 10)
			b = append(b, '\n')
			out.Write(b)
			node := &stage{prime: cand}
			if tail != nil {
				tail.next = node
			} else {
				head = node
			}
			tail = node
			found++
		}
		cand++
	}
}
