package main

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
)

func main() {
	n := 200
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 1 {
			n = v
		}
	}

	rowBytes := (n + 7) / 8
	invN := 2.0 / float64(n)
	rowBuf := make([]byte, rowBytes)

	w := bufio.NewWriterSize(os.Stdout, 64*1024)
	defer w.Flush()

	fmt.Fprintf(w, "P4\n%d %d\n", n, n)

	for y := 0; y < n; y++ {
		ci := float64(float64(y)*invN) - 1.0
		var byteAcc byte
		bitNum := 0
		rowIdx := 0

		for x := 0; x < n; x++ {
			cr := float64(float64(x)*invN) - 1.5
			zr := 0.0
			zi := 0.0
			tr := 0.0
			ti := 0.0

			for i := 0; i < 50 && tr+ti <= 4.0; i++ {
				zi = float64((zr+zr)*zi) + ci
				zr = tr - ti + cr
				tr = zr * zr
				ti = zi * zi
			}

			byteAcc <<= 1
			if tr+ti <= 4.0 {
				byteAcc |= 1
			}
			bitNum++
			if bitNum == 8 {
				rowBuf[rowIdx] = byteAcc
				rowIdx++
				byteAcc = 0
				bitNum = 0
			}
		}

		if bitNum != 0 {
			rowBuf[rowIdx] = byteAcc << uint(8-bitNum)
		}
		_, _ = w.Write(rowBuf)
	}
}
