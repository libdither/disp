package main

import (
	"bufio"
	"os"
	"strconv"
)

const (
	lineWidth = 60
	im        = 139968
	ia        = 3877
	ic        = 29573
	alu       = "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
)

type baseProb struct {
	b byte
	p float64
}

func makeCumulative(table []baseProb) {
	cp := 0.0
	for i := range table {
		cp += table[i].p
		table[i].p = cp
	}
	table[len(table)-1].p = 1.0
}

func repeatFasta(w *bufio.Writer, header string, seq string, count int) {
	_, _ = w.WriteString(header)
	if count <= 0 {
		return
	}
	seqLen := len(seq)
	extended := make([]byte, seqLen+lineWidth)
	copy(extended, seq)
	copy(extended[seqLen:], seq[:lineWidth])

	pos := 0
	rem := count
	for rem > 0 {
		chunk := lineWidth
		if rem < chunk {
			chunk = rem
		}
		_, _ = w.Write(extended[pos : pos+chunk])
		_ = w.WriteByte('\n')
		pos += chunk
		if pos >= seqLen {
			pos -= seqLen
		}
		rem -= chunk
	}
}

func randomFasta(w *bufio.Writer, header string, table []baseProb, count int, seed *int) {
	_, _ = w.WriteString(header)
	if count <= 0 {
		return
	}
	const invIM = 1.0 / float64(im)
	var line [lineWidth + 1]byte
	s := *seed
	rem := count
	for rem > 0 {
		chunk := lineWidth
		if rem < chunk {
			chunk = rem
		}
		for i := 0; i < chunk; i++ {
			s = (s*ia + ic) % im
			r := float64(s) * invIM
			j := 0
			for table[j].p < r {
				j++
			}
			line[i] = table[j].b
		}
		line[chunk] = '\n'
		_, _ = w.Write(line[:chunk+1])
		rem -= chunk
	}
	*seed = s
}

func main() {
	n := 1000
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 0 {
			n = v
		}
	}

	iub := []baseProb{
		{'a', 0.27}, {'c', 0.12}, {'g', 0.12}, {'t', 0.27},
		{'B', 0.02}, {'D', 0.02}, {'H', 0.02}, {'K', 0.02},
		{'M', 0.02}, {'N', 0.02}, {'R', 0.02}, {'S', 0.02},
		{'V', 0.02}, {'W', 0.02}, {'Y', 0.02},
	}
	homoSapiens := []baseProb{
		{'a', 0.3029549426680},
		{'c', 0.1979883004921},
		{'g', 0.1975473066391},
		{'t', 0.3015094502008},
	}
	makeCumulative(iub)
	makeCumulative(homoSapiens)

	w := bufio.NewWriterSize(os.Stdout, 64*1024)
	defer w.Flush()

	seed := 42
	repeatFasta(w, ">ONE Homo sapiens alu\n", alu, 2*n)
	randomFasta(w, ">TWO IUB ambiguity codes\n", iub, 3*n, &seed)
	randomFasta(w, ">THREE Homo sapiens frequency\n", homoSapiens, 5*n, &seed)
}
