package main

import (
	"fmt"
	"math"
	"os"
	"strconv"
)

func evalA(i, j int) float64 {
	return 1.0 / float64((i+j)*(i+j+1)/2+i+1)
}

func mulAv(n int, v, av []float64) {
	for i := 0; i < n; i++ {
		sum := 0.0
		for j := 0; j < n; j++ {
			sum += float64(evalA(i, j) * v[j])
		}
		av[i] = sum
	}
}

func mulAtv(n int, v, atv []float64) {
	for i := 0; i < n; i++ {
		sum := 0.0
		for j := 0; j < n; j++ {
			sum += float64(evalA(j, i) * v[j])
		}
		atv[i] = sum
	}
}

func mulAtAv(n int, v, atav, tmp []float64) {
	mulAv(n, v, tmp)
	mulAtv(n, tmp, atav)
}

func main() {
	n := 100
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 1 {
			n = v
		}
	}

	u := make([]float64, n)
	v := make([]float64, n)
	tmp := make([]float64, n)
	for i := 0; i < n; i++ {
		u[i] = 1.0
	}

	for i := 0; i < 10; i++ {
		mulAtAv(n, u, v, tmp)
		mulAtAv(n, v, u, tmp)
	}

	vBv := 0.0
	vv := 0.0
	for i := 0; i < n; i++ {
		vBv += float64(u[i] * v[i])
		vv += float64(v[i] * v[i])
	}

	fmt.Printf("%.9f\n", math.Sqrt(vBv/vv))
}
