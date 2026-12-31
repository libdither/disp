package main

import (
	"fmt"
	"os"
	"strconv"
)

func argument() int {
	if len(os.Args) < 2 {
		return 20
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil || n <= 0 {
		panic("expected positive N")
	}
	return n
}

type clause struct{ vars, positive uint32 }
type formula [130]clause

func search(f *formula, assigned, truth uint32) (uint32, bool) {
	for {
		before := assigned
		for _, c := range f {
			if ^(truth^c.positive)&assigned&c.vars != 0 {
				continue
			}
			free := c.vars &^ assigned
			if free == 0 {
				return 0, false
			}
			if free&(free-1) == 0 {
				assigned |= free
				truth |= free & c.positive
			}
		}
		if assigned == before {
			break
		}
	}
	if assigned == 1<<30-1 {
		return truth, true
	}
	bit := (assigned + 1) &^ assigned
	if model, ok := search(f, assigned|bit, truth); ok {
		return model, true
	}
	return search(f, assigned|bit, truth|bit)
}
func main() {
	n := argument()
	state, h := uint64(0x123456789abcdef0), uint64(0xcbf29ce484222325)
	sat := 0
	for i := 0; i < n; i++ {
		var f formula
		for j := range f {
			for k := 0; k < 3; {
				state = state*6364136223846793005 + 1442695040888963407
				bit := uint32(1) << ((state >> 33) % 30)
				if f[j].vars&bit != 0 {
					continue
				}
				f[j].vars |= bit
				if state>>32&1 != 0 {
					f[j].positive |= bit
				}
				k++
			}
		}
		if model, ok := search(&f, 0, 0); ok {
			sat++
			for j := 0; j < 30; j++ {
				h = (h ^ uint64(model>>j&1)) * 1099511628211
			}
		}
	}
	fmt.Printf("%d %d %016x\n", sat, n-sat, h)
}
