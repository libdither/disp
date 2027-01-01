package main

import (
	"fmt"
	"os"
	"strconv"
)

// Reverse the determining path from the edit to the displaced stay.
func redirect(owner []int, root int) []int {
	prev := root
	var plan []int
	for owner[root] != root {
		parent := owner[root]
		owner[root] = prev
		plan = append(plan, parent)
		prev, root = root, parent
	}
	owner[root] = prev
	return plan
}

func main() {
	n := 50
	if len(os.Args) > 1 {
		n, _ = strconv.Atoi(os.Args[1])
	}
	scale, offset := 3*n+1, 3*n+2
	value := make([]int64, offset+1)
	owner := make([]int, offset+1)
	for i := range owner {
		owner[i] = i
	}
	value[scale], value[offset] = 10, 1000
	for i := 0; i < n; i++ {
		owner[i] = i + 1
		src := n + i + 1
		value[src] = int64(i + 1)
		owner[src+n] = src
		value[src+n] = value[src]*10 + 1000
	}
	var checksum int64
	for _, change := range []struct {
		edit   int
		target int64
	}{{0, 0}, {2 * n, 17}, {3 * n, 1050}, {scale, 5}, {offset, 2000}} {
		edit := change.edit
		plan := redirect(owner, edit)
		stay := edit
		if len(plan) > 0 {
			stay = plan[len(plan)-1]
		}
		if edit >= scale {
			for i := 2*n + 1; i <= 3*n; i++ {
				plan = append(plan, i)
			}
		} else if edit > n && edit <= 2*n {
			plan = append(plan, edit+n)
		}
		steps := 10
		if edit == 0 {
			steps = 100
		}
		for step := 0; step < steps; step++ {
			value[edit] = change.target
			if edit == 0 {
				value[edit] = int64(step)
			}
			for _, dst := range plan {
				x := value[owner[dst]]
				if dst > 2*n {
					x = x*value[scale] + value[offset]
				} else if dst > n {
					x = (x - value[offset]) / value[scale]
				}
				value[dst] = x
				checksum += x
			}
		}
		redirect(owner, stay)
	}
	fmt.Println(checksum, value[n], value[2*n], value[3*n])
}
