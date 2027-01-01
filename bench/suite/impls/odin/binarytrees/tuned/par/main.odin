package main

import "core:fmt"
import "core:os"
import "core:strconv"
import "core:thread"

Node :: struct { l, r: i32 }

Arena :: struct {
	nodes: []Node,
	top:   i32,
}

build :: proc(a: ^Arena, d: int) -> i32 {
	#no_bounds_check {
		idx := a.top
		a.top += 1
		if d > 0 {
			l := build(a, d - 1)
			r := build(a, d - 1)
			a.nodes[idx] = {l, r}
		} else {
			a.nodes[idx] = {-1, -1}
		}
		return idx
	}
}

check :: proc(nodes: []Node, idx: i32) -> i64 {
	#no_bounds_check {
		n := nodes[idx]
		if n.l < 0 { return 1 }
		return 1 + check(nodes, n.l) + check(nodes, n.r)
	}
}

Job :: struct {
	depth: int,
	iters: i64,
	sum:   i64,
}

run_job :: proc(j: ^Job) {
	nodes := make([]Node, 1 << uint(j.depth + 1))
	defer delete(nodes)
	a := Arena{nodes = nodes}
	sum: i64
	for _ in 0 ..< j.iters {
		a.top = 0
		root := build(&a, j.depth)
		sum += check(nodes, root)
	}
	j.sum = sum
}

main :: proc() {
	n := 10
	if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
	n = max(n, 6)

	stretch_nodes := make([]Node, 1 << uint(n + 2))
	sa := Arena{nodes = stretch_nodes}
	sroot := build(&sa, n + 1)
	fmt.printf("stretch tree of depth %d\t check: %d\n", n + 1, check(stretch_nodes, sroot))
	delete(stretch_nodes)

	ll_nodes := make([]Node, 1 << uint(n + 1))
	defer delete(ll_nodes)
	la := Arena{nodes = ll_nodes}
	lroot := build(&la, n)

	cpus := clamp(os.get_processor_core_count(), 1, 16)
	for d := 4; d <= n; d += 2 {
		iters := i64(1) << uint(n - d + 4)
		nt := int(min(i64(cpus), iters))
		if nt > 1 && iters >= 8 {
			jobs: [16]Job
			threads: [16]^thread.Thread
			for t in 0 ..< nt {
				lo := (iters * i64(t)) / i64(nt)
				hi := (iters * i64(t + 1)) / i64(nt)
				jobs[t] = Job{depth = d, iters = hi - lo}
				if t + 1 < nt {
					threads[t] = thread.create_and_start_with_poly_data(&jobs[t], run_job)
				}
			}
			run_job(&jobs[nt - 1])
			total := jobs[nt - 1].sum
			for t in 0 ..< nt - 1 {
				thread.join(threads[t])
				thread.destroy(threads[t])
				total += jobs[t].sum
			}
			fmt.printf("%d\t trees of depth %d\t check: %d\n", iters, d, total)
		} else {
			j := Job{depth = d, iters = iters}
			run_job(&j)
			fmt.printf("%d\t trees of depth %d\t check: %d\n", iters, d, j.sum)
		}
	}
	fmt.printf("long lived tree of depth %d\t check: %d\n", n, check(ll_nodes, lroot))
}
