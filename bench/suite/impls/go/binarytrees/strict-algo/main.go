package main

import (
	"bufio"
	"fmt"
	"os"
	"strconv"
)

type node struct {
	left  int32
	right int32
}

type tree struct {
	nodes []node
	root  int32
}

func buildRec(nodes []node, pos int32, depth int) (int32, int32) {
	idx := pos
	pos++
	if depth > 0 {
		var l, r int32
		l, pos = buildRec(nodes, pos, depth-1)
		r, pos = buildRec(nodes, pos, depth-1)
		nodes[idx] = node{left: l, right: r}
	} else {
		nodes[idx] = node{left: -1, right: -1}
	}
	return idx, pos
}

func buildTree(depth int) tree {
	count := (1 << (depth + 1)) - 1
	nodes := make([]node, count)
	root, _ := buildRec(nodes, 0, depth)
	return tree{nodes: nodes, root: root}
}

func checkRec(nodes []node, idx int32) int {
	n := nodes[idx]
	if n.left < 0 {
		return 1
	}
	return 1 + checkRec(nodes, n.left) + checkRec(nodes, n.right)
}

func (t tree) check() int {
	return checkRec(t.nodes, t.root)
}

func main() {
	n := 10
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 0 {
			n = v
		}
	}

	const minDepth = 4
	maxDepth := n
	if minDepth+2 > maxDepth {
		maxDepth = minDepth + 2
	}
	stretchDepth := maxDepth + 1

	w := bufio.NewWriter(os.Stdout)
	defer w.Flush()

	stretchCheck := buildTree(stretchDepth).check()
	fmt.Fprintf(w, "stretch tree of depth %d\t check: %d\n", stretchDepth, stretchCheck)

	longLivedTree := buildTree(maxDepth)

	for depth := minDepth; depth <= maxDepth; depth += 2 {
		iterations := 1 << (maxDepth - depth + minDepth)
		total := 0
		for i := 0; i < iterations; i++ {
			total += buildTree(depth).check()
		}
		fmt.Fprintf(w, "%d\t trees of depth %d\t check: %d\n", iterations, depth, total)
	}

	fmt.Fprintf(w, "long lived tree of depth %d\t check: %d\n", maxDepth, longLivedTree.check())
}
