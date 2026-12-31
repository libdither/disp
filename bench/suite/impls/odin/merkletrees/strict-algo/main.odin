package main

import "core:fmt"
import "core:os"
import "core:strconv"

Node :: struct { hash: u64, left, right: ^Node }

mix :: proc(x: u64) -> u64 {
    a := (x ~ (x >> 30)) * 0xbf58476d1ce4e5b9
    b := (a ~ (a >> 27)) * 0x94d049bb133111eb
    return b ~ (b >> 31)
}

combine :: proc(a, b: u64) -> u64 {
    return mix(a ~ ((b << 17) | (b >> 47)) ~ 0xd1b54a32d192ed03)
}

build :: proc(depth: int, index: u64) -> ^Node {
    p := new(Node)
    if depth == 0 {
        p.hash = mix(index ~ 0x9e3779b97f4a7c15)
    } else {
        p.left = build(depth-1, index << 1)
        p.right = build(depth-1, (index << 1) | 1)
        p.hash = combine(p.left.hash, p.right.hash)
    }
    return p
}

verify :: proc(p: ^Node) -> i64 {
    defer free(p)
    if p.left == nil { return 1 }
    ok := p.hash == combine(p.left.hash, p.right.hash)
    l, r := verify(p.left), verify(p.right)
    return ok && l > 0 && r > 0 ? l+r+1 : 0
}

main :: proc() {
    n := 10
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    root := build(n, 0)
    hash := root.hash
    fmt.printf("%016x %d\n", hash, verify(root))
}
