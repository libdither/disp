package main

import "core:fmt"
import "core:os"
import "core:strconv"

Node :: struct { left, right: ^Node }

tree :: proc(depth: int) -> ^Node {
    p := new(Node)
    if depth > 0 {
        p.left = tree(depth-1)
        p.right = tree(depth-1)
    }
    return p
}

check :: proc(p: ^Node) -> i64 {
    if p.left == nil { return 1 }
    return 1 + check(p.left) + check(p.right)
}

release :: proc(p: ^Node) {
    if p.left != nil {
        release(p.left)
        release(p.right)
    }
    free(p)
}

temporary :: proc(depth: int) -> i64 {
    p := tree(depth)
    defer release(p)
    return check(p)
}

main :: proc() {
    n := 10
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    n = max(n, 6)
    fmt.printf("stretch tree of depth %d\t check: %d\n", n+1, temporary(n+1))
    long := tree(n)
    defer release(long)
    for d := 4; d <= n; d += 2 {
        iterations := i64(1) << uint(n-d+4)
        total: i64
        for _ in 0..<iterations { total += temporary(d) }
        fmt.printf("%d\t trees of depth %d\t check: %d\n", iterations, d, total)
    }
    fmt.printf("long lived tree of depth %d\t check: %d\n", n, check(long))
}
