package main

import (
	"bufio"
	"io"
	"os"
)

func buildCompTable() [256]byte {
	var comp [256]byte
	for i := 0; i < 256; i++ {
		comp[i] = byte(i)
	}
	pairs := [][2]byte{
		{'A', 'T'}, {'B', 'V'}, {'C', 'G'}, {'D', 'H'},
		{'G', 'C'}, {'H', 'D'}, {'K', 'M'}, {'M', 'K'},
		{'N', 'N'}, {'R', 'Y'}, {'S', 'S'}, {'T', 'A'},
		{'U', 'A'}, {'V', 'B'}, {'W', 'W'}, {'Y', 'R'},
	}
	for _, p := range pairs {
		comp[p[0]] = p[1]
		comp[p[0]+32] = p[1]
	}
	return comp
}

func flushRevComp(w *bufio.Writer, seq []byte, comp *[256]byte) {
	if len(seq) == 0 {
		return
	}
	for i, j := 0, len(seq)-1; i <= j; i, j = i+1, j-1 {
		seq[i], seq[j] = comp[seq[j]], comp[seq[i]]
	}
	for i := 0; i < len(seq); i += 60 {
		end := i + 60
		if end > len(seq) {
			end = len(seq)
		}
		_, _ = w.Write(seq[i:end])
		_ = w.WriteByte('\n')
	}
}

func main() {
	comp := buildCompTable()
	r := bufio.NewReaderSize(os.Stdin, 64*1024)
	w := bufio.NewWriterSize(os.Stdout, 64*1024)
	defer w.Flush()

	seq := make([]byte, 0, 1<<16)

	for {
		line, err := r.ReadBytes('\n')
		if len(line) > 0 {
			if line[0] == '>' {
				flushRevComp(w, seq, &comp)
				seq = seq[:0]
				_, _ = w.Write(line)
			} else {
				for _, b := range line {
					if b != '\n' && b != '\r' {
						seq = append(seq, b)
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

	flushRevComp(w, seq, &comp)
}
