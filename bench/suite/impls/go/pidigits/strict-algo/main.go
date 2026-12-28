package main

import (
	"bufio"
	"fmt"
	"math/big"
	"os"
	"strconv"
)

func main() {
	n := 30
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 0 {
			n = v
		}
	}

	w := bufio.NewWriterSize(os.Stdout, 16*1024)
	defer w.Flush()

	acc := big.NewInt(0)
	den := big.NewInt(1)
	num := big.NewInt(1)
	tmp1 := new(big.Int)
	tmp2 := new(big.Int)
	rem := new(big.Int)
	d3 := new(big.Int)
	kBig := new(big.Int)
	k2Big := new(big.Int)

	big3 := big.NewInt(3)
	big10 := big.NewInt(10)

	var line [10]byte
	var k int64
	col := 0

	for i := 0; i < n; {
		k++
		k2 := 2*k + 1

		tmp1.Lsh(num, 1)
		acc.Add(acc, tmp1)
		k2Big.SetInt64(k2)
		acc.Mul(acc, k2Big)
		den.Mul(den, k2Big)
		kBig.SetInt64(k)
		num.Mul(num, kBig)

		if acc.Cmp(num) < 0 {
			continue
		}

		tmp1.Mul(num, big3)
		tmp1.Add(tmp1, acc)
		d3.QuoRem(tmp1, den, rem)

		tmp2.Add(rem, num)
		if tmp2.Cmp(den) >= 0 {
			continue
		}

		line[col] = byte('0' + d3.Int64())
		col++
		i++

		if col == 10 {
			_, _ = w.Write(line[:])
			fmt.Fprintf(w, "\t:%d\n", i)
			col = 0
		}

		tmp1.Mul(den, d3)
		acc.Sub(acc, tmp1)
		acc.Mul(acc, big10)
		num.Mul(num, big10)
	}

	if col > 0 {
		for col < 10 {
			line[col] = ' '
			col++
		}
		_, _ = w.Write(line[:])
		fmt.Fprintf(w, "\t:%d\n", n)
	}
}
