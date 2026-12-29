package main

import (
	"bufio"
	"bytes"
	"fmt"
	"io"
	"os"
	"sort"
)

var baseEnc = [256]byte{
	'a': 0, 'A': 0,
	'c': 1, 'C': 1,
	'g': 2, 'G': 2,
	't': 3, 'T': 3,
}

var isBase = [256]bool{
	'a': true, 'A': true,
	'c': true, 'C': true,
	'g': true, 'G': true,
	't': true, 'T': true,
}

type kmerTable struct {
	keys  []uint64 // stored as key+1; 0 means empty slot
	vals  []uint32
	mask  uint64
	shift uint
	size  int
	limit int
}

func newKmerTable(capPow2 int) kmerTable {
	if capPow2 < 64 {
		capPow2 = 64
	}
	bits := uint(0)
	for (1 << bits) < capPow2 {
		bits++
	}
	sz := 1 << bits
	return kmerTable{
		keys:  make([]uint64, sz),
		vals:  make([]uint32, sz),
		mask:  uint64(sz - 1),
		shift: 64 - bits,
		limit: (sz * 2) / 3,
	}
}

func (t *kmerTable) grow() {
	oldKeys := t.keys
	oldVals := t.vals
	newSz := len(oldKeys) * 2
	t.keys = make([]uint64, newSz)
	t.vals = make([]uint32, newSz)
	t.mask = uint64(newSz - 1)
	t.shift--
	t.limit = (newSz * 2) / 3
	for i, k := range oldKeys {
		if k == 0 {
			continue
		}
		idx := ((k * 11400714819323198485) >> t.shift) & t.mask
		for t.keys[idx] != 0 {
			idx = (idx + 1) & t.mask
		}
		t.keys[idx] = k
		t.vals[idx] = oldVals[i]
	}
}

func (t *kmerTable) inc(key uint64) {
	if t.size >= t.limit {
		t.grow()
	}
	k := key + 1
	idx := ((k * 11400714819323198485) >> t.shift) & t.mask
	for {
		ek := t.keys[idx]
		if ek == k {
			t.vals[idx]++
			return
		}
		if ek == 0 {
			t.keys[idx] = k
			t.vals[idx] = 1
			t.size++
			return
		}
		idx = (idx + 1) & t.mask
	}
}

func (t *kmerTable) get(key uint64) uint32 {
	k := key + 1
	idx := ((k * 11400714819323198485) >> t.shift) & t.mask
	for {
		ek := t.keys[idx]
		if ek == k {
			return t.vals[idx]
		}
		if ek == 0 {
			return 0
		}
		idx = (idx + 1) & t.mask
	}
}

func readSectionThree(r *bufio.Reader) []byte {
	inThree := false
	seq := make([]byte, 0, 1<<16)
	for {
		line, err := r.ReadBytes('\n')
		if len(line) > 0 {
			if line[0] == '>' {
				if inThree {
					break
				}
				if bytes.HasPrefix(line, []byte(">THREE")) {
					inThree = true
				}
			} else if inThree {
				for _, b := range line {
					if isBase[b] {
						seq = append(seq, baseEnc[b])
					}
				}
			}
		}
		if err == io.EOF {
			break
		}
		if err != nil {
			os.Exit(1)
		}
	}
	return seq
}

type freqEntry struct {
	key   string
	count uint64
}

func printFreqs(w *bufio.Writer, entries []freqEntry, total int) {
	sort.Slice(entries, func(i, j int) bool {
		if entries[i].count != entries[j].count {
			return entries[i].count > entries[j].count
		}
		return entries[i].key < entries[j].key
	})
	denom := uint64(total)
	if denom == 0 {
		denom = 1
	}
	for _, e := range entries {
		scaled := (200000*e.count + denom) / (2 * denom)
		fmt.Fprintf(w, "%s %d.%03d\n", e.key, scaled/1000, scaled%1000)
	}
}

func countPattern(seq []byte, pat string) uint32 {
	k := len(pat)
	if len(seq) < k {
		return 0
	}
	initCap := 64
	if k == 4 {
		initCap = 512
	} else if k == 6 {
		initCap = 8192
	} else if k >= 12 {
		est := len(seq)
		if est > 1<<20 {
			est = 1 << 20
		}
		initCap = 1024
		for initCap < est {
			initCap <<= 1
		}
	}
	ht := newKmerTable(initCap)
	mask := (uint64(1) << (2 * k)) - 1
	var key uint64
	for i := 0; i < k-1; i++ {
		key = (key << 2) | uint64(seq[i])
	}
	for i := k - 1; i < len(seq); i++ {
		key = ((key << 2) | uint64(seq[i])) & mask
		ht.inc(key)
	}
	var target uint64
	for i := 0; i < k; i++ {
		target = (target << 2) | uint64(baseEnc[pat[i]])
	}
	return ht.get(target)
}

func main() {
	r := bufio.NewReaderSize(os.Stdin, 64*1024)
	seq := readSectionThree(r)

	var c1 [4]uint64
	for _, b := range seq {
		c1[b]++
	}
	var c2 [16]uint64
	for i := 0; i+1 < len(seq); i++ {
		c2[(seq[i]<<2)|seq[i+1]]++
	}

	const bases = "ACGT"
	e1 := make([]freqEntry, 4)
	for i := 0; i < 4; i++ {
		e1[i] = freqEntry{key: bases[i : i+1], count: c1[i]}
	}
	e2 := make([]freqEntry, 16)
	for i := 0; i < 4; i++ {
		for j := 0; j < 4; j++ {
			e2[i*4+j] = freqEntry{
				key:   string([]byte{bases[i], bases[j]}),
				count: c2[i*4+j],
			}
		}
	}

	w := bufio.NewWriter(os.Stdout)
	defer w.Flush()

	printFreqs(w, e1, len(seq))
	_ = w.WriteByte('\n')
	denom2 := len(seq) - 1
	if denom2 < 1 {
		denom2 = 1
	}
	printFreqs(w, e2, denom2)
	_ = w.WriteByte('\n')

	patterns := [5]string{
		"GGT",
		"GGTA",
		"GGTATT",
		"GGTATTTTAATT",
		"GGTATTTTAATTTATAGT",
	}
	for _, pat := range patterns {
		fmt.Fprintf(w, "%d\t%s\n", countPattern(seq, pat), pat)
	}
}
