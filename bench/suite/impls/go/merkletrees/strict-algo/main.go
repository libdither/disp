package main

import (
	"fmt"
	"os"
	"strconv"
)

type merkleNode struct {
	hash  uint64
	left  int32
	right int32
}

func mix64(x uint64) uint64 {
	x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9
	x = (x ^ (x >> 27)) * 0x94D049BB133111EB
	return x ^ (x >> 31)
}

func nodeHash(lh, rh uint64) uint64 {
	rot := (rh << 17) | (rh >> 47)
	return mix64(lh ^ rot ^ 0xD1B54A32D192ED03)
}

func buildRec(nodes []merkleNode, pos int32, depth int, idx uint64) (int32, int32) {
	slot := pos
	pos++
	if depth == 0 {
		nodes[slot] = merkleNode{
			hash:  mix64(idx ^ 0x9E3779B97F4A7C15),
			left:  -1,
			right: -1,
		}
		return slot, pos
	}
	var leftIdx, rightIdx int32
	leftIdx, pos = buildRec(nodes, pos, depth-1, idx<<1)
	rightIdx, pos = buildRec(nodes, pos, depth-1, (idx<<1)|1)
	h := nodeHash(nodes[leftIdx].hash, nodes[rightIdx].hash)
	nodes[slot] = merkleNode{
		hash:  h,
		left:  leftIdx,
		right: rightIdx,
	}
	return slot, pos
}

func verify(nodes []merkleNode, slot int32) uint64 {
	n := nodes[slot]
	if n.left < 0 {
		return 1
	}
	expected := nodeHash(nodes[n.left].hash, nodes[n.right].hash)
	if n.hash != expected {
		return 0
	}
	lc := verify(nodes, n.left)
	if lc == 0 {
		return 0
	}
	rc := verify(nodes, n.right)
	if rc == 0 {
		return 0
	}
	return 1 + lc + rc
}

func main() {
	depth := 10
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.Atoi(os.Args[1]); err == nil && v >= 0 {
			depth = v
		}
	}

	totalNodes := (1 << (depth + 1)) - 1
	nodes := make([]merkleNode, totalNodes)
	root, _ := buildRec(nodes, 0, depth, 0)
	verified := verify(nodes, root)
	fmt.Printf("%016x %d\n", nodes[root].hash, verified)
}
