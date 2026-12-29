package main

import (
	"fmt"
	"os"
	"strconv"
)

const (
	cacheCap = 256
	keySpace = 512
	fnvPrime = uint64(1099511628211)
)

type lruNode struct {
	key  uint64
	val  uint64
	prev int16
	next int16
}

type lruCache struct {
	slotOfKey [keySpace]int16
	nodes     [cacheCap]lruNode
	head      int16
	tail      int16
	size      int
}

func newLRUCache() lruCache {
	c := lruCache{head: -1, tail: -1}
	for i := range c.slotOfKey {
		c.slotOfKey[i] = -1
	}
	return c
}

func (c *lruCache) moveToFront(idx int16) {
	if idx == c.head {
		return
	}
	p := c.nodes[idx].prev
	n := c.nodes[idx].next
	if p != -1 {
		c.nodes[p].next = n
	}
	if n != -1 {
		c.nodes[n].prev = p
	} else {
		c.tail = p
	}
	c.nodes[idx].prev = -1
	c.nodes[idx].next = c.head
	if c.head != -1 {
		c.nodes[c.head].prev = idx
	}
	c.head = idx
	if c.tail == -1 {
		c.tail = idx
	}
}

func (c *lruCache) get(key uint64) (uint64, bool) {
	idx := c.slotOfKey[key]
	if idx == -1 {
		return 0, false
	}
	c.moveToFront(idx)
	return c.nodes[idx].val, true
}

func (c *lruCache) put(key, val uint64) bool {
	if idx := c.slotOfKey[key]; idx != -1 {
		c.nodes[idx].val = val
		c.moveToFront(idx)
		return false
	}
	evicted := false
	var idx int16
	if c.size == cacheCap {
		evicted = true
		idx = c.tail
		c.slotOfKey[c.nodes[idx].key] = -1
		p := c.nodes[idx].prev
		c.tail = p
		if p != -1 {
			c.nodes[p].next = -1
		} else {
			c.head = -1
		}
	} else {
		idx = int16(c.size)
		c.size++
	}
	c.nodes[idx] = lruNode{
		key:  key,
		val:  val,
		prev: -1,
		next: c.head,
	}
	if c.head != -1 {
		c.nodes[c.head].prev = idx
	} else {
		c.tail = idx
	}
	c.head = idx
	c.slotOfKey[key] = idx
	return evicted
}

func main() {
	var n uint64 = 2000
	if len(os.Args) > 1 && os.Args[1] != "" {
		if v, err := strconv.ParseUint(os.Args[1], 10, 64); err == nil {
			n = v
		}
	}

	cache := newLRUCache()
	var state uint64 = 0x123456789ABCDEF0
	var checksum uint64 = 0xCBF29CE484222325
	var hits, misses, evictions uint64

	for step := uint64(0); step < n; step++ {
		state = state*6364136223846793005 + 1442695040888963407
		op := (state >> 32) % 10
		key := (state >> 16) & 511
		if op < 6 {
			if val, ok := cache.get(key); ok {
				hits++
				checksum = (checksum ^ val) * fnvPrime
			} else {
				misses++
				checksum = (checksum ^ (key + 1)) * fnvPrime
			}
		} else {
			val := ((state >> 8) ^ step) & 0xFFFFFFFF
			if cache.put(key, val) {
				evictions++
			}
		}
	}

	for cur := cache.head; cur != -1; cur = cache.nodes[cur].next {
		entry := cache.nodes[cur]
		checksum = (checksum ^ ((entry.key << 32) | entry.val)) * fnvPrime
	}

	fmt.Printf("%d %d %d %d %016x\n", hits, misses, evictions, cache.size, checksum)
}
