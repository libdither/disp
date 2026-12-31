package main

import (
	"fmt"
	"os"
	"strconv"
)

func argument() int {
	if len(os.Args) < 2 {
		return 2000
	}
	n, err := strconv.Atoi(os.Args[1])
	if err != nil || n <= 0 {
		panic("expected positive N")
	}
	return n
}

type edge struct {
	to     int
	weight uint64
}
type entry struct {
	id int
	d  uint64
}
type queue []entry

func (q *queue) push(x entry) {
	*q = append(*q, x)
	a := *q
	i := len(a) - 1
	for i > 0 && a[(i-1)/2].d > x.d {
		a[i] = a[(i-1)/2]
		i = (i - 1) / 2
	}
	a[i] = x
}
func (q *queue) pop() entry {
	a := *q
	root, last := a[0], a[len(a)-1]
	a = a[:len(a)-1]
	*q = a
	if len(a) == 0 {
		return root
	}
	i := 0
	for 2*i+1 < len(a) {
		child := 2*i + 1
		if child+1 < len(a) && a[child+1].d < a[child].d {
			child++
		}
		if last.d <= a[child].d {
			break
		}
		a[i] = a[child]
		i = child
	}
	a[i] = last
	return root
}
func tarjan(edges [][]edge) (int, int) {
	n := len(edges)
	index, low, cursor := make([]int, n), make([]int, n), make([]int, n)
	active := make([]bool, n)
	stack, frames := make([]int, 0, n), make([]int, 0, n)
	count, largest, clock := 0, 0, 0
	for root := range edges {
		if index[root] != 0 {
			continue
		}
		frames = append(frames, root)
		for len(frames) > 0 {
			u := frames[len(frames)-1]
			if index[u] == 0 {
				clock++
				index[u], low[u] = clock, clock
				stack = append(stack, u)
				active[u] = true
			}
			if cursor[u] < len(edges[u]) {
				v := edges[u][cursor[u]].to
				cursor[u]++
				if index[v] == 0 {
					frames = append(frames, v)
				} else if active[v] && index[v] < low[u] {
					low[u] = index[v]
				}
				continue
			}
			frames = frames[:len(frames)-1]
			if len(frames) > 0 {
				p := frames[len(frames)-1]
				if low[u] < low[p] {
					low[p] = low[u]
				}
			}
			if low[u] == index[u] {
				start := len(stack)
				for {
					v := stack[len(stack)-1]
					stack = stack[:len(stack)-1]
					active[v] = false
					if v == u {
						break
					}
				}
				if size := start - len(stack); size > largest {
					largest = size
				}
				count++
			}
		}
	}
	return count, largest
}
func main() {
	n := argument()
	state := uint64(0x123456789abcdef0)
	draw := func() uint64 { state ^= state << 13; state ^= state >> 7; state ^= state << 17; return state }
	edges := make([][]edge, n)
	for i := 0; i < 3*n; i++ {
		u := draw() % uint64(n)
		v := draw() % uint64(n)
		edges[u] = append(edges[u], edge{int(v), draw()%1000 + 1})
	}
	count, largest := tarjan(edges)
	dist := make([]uint64, n)
	for i := 1; i < n; i++ {
		dist[i] = ^uint64(0)
	}
	q := queue{{0, 0}}
	reachable, sum := 0, uint64(0)
	for len(q) > 0 {
		x := q.pop()
		if x.d != dist[x.id] {
			continue
		}
		reachable++
		sum += x.d
		for _, e := range edges[x.id] {
			if d := x.d + e.weight; d < dist[e.to] {
				dist[e.to] = d
				q.push(entry{e.to, d})
			}
		}
	}
	fmt.Printf("%d %d %d %016x\n", count, largest, reachable, sum)
}
