package main

import "core:fmt"
import "core:os"
import "core:strconv"

Entry :: struct { prev, next: int, value: u64, present: bool }
Cache :: struct { entries: [512]Entry, head, tail: int }

unlink :: proc(c: ^Cache, k: int) {
    e := c.entries[k]
    if e.prev < 0 { c.head = e.next } else { c.entries[e.prev].next = e.next }
    if e.next < 0 { c.tail = e.prev } else { c.entries[e.next].prev = e.prev }
    c.entries[k].present = false
}

main :: proc() {
    n := 2000
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    c := Cache{head = -1, tail = -1}
    state := u64(0x123456789abcdef0)
    hash := u64(0xcbf29ce484222325)
    hits, misses, evictions, size := 0, 0, 0, 0
    for step in 0..<n {
        state = state*6364136223846793005 + 1442695040888963407
        k := int((state >> 16) & 511)
        e := &c.entries[k]
        if (state >> 32) % 10 < 6 {
            if !e.present {
                misses += 1
                hash = (hash ~ u64(k+1)) * 1099511628211
                continue
            }
            hits += 1
            hash = (hash ~ e.value) * 1099511628211
        } else {
            e.value = ((state >> 8) ~ u64(step)) & 0xffffffff
        }
        if e.present {
            unlink(&c, k)
        } else if size == 256 {
            unlink(&c, c.tail)
            evictions += 1
        } else { size += 1 }
        e.prev, e.next, e.present = -1, c.head, true
        if c.head < 0 { c.tail = k } else { c.entries[c.head].prev = k }
        c.head = k
    }
    for k := c.head; k >= 0; k = c.entries[k].next {
        hash = (hash ~ ((u64(k) << 32) | c.entries[k].value)) * 1099511628211
    }
    fmt.printf("%d %d %d %d %016x\n", hits, misses, evictions, size, hash)
}
