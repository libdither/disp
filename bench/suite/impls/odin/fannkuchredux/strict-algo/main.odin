package main

import "core:fmt"
import "core:os"
import "core:strconv"
import "core:slice"

main :: proc() {
    n := 7
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    p, work, count := make([]int, n), make([]int, n), make([]int, n)
    defer delete(p)
    defer delete(work)
    defer delete(count)
    for i in 0..<n { p[i], count[i] = i, i+1 }
    checksum, best, sign := 0, 0, 1
    for {
        copy(work, p)
        flips := 0
        for work[0] != 0 {
            slice.reverse(work[:work[0]+1])
            flips += 1
        }
        checksum += sign * flips
        sign = -sign
        best = max(best, flips)
        r := 1
        for ; r < n; r += 1 {
            first := p[0]
            copy(p[:r], p[1:r+1])
            p[r] = first
            count[r] -= 1
            if count[r] > 0 { break }
            count[r] = r+1
        }
        if r == n { break }
    }
    fmt.printf("%d\nPfannkuchen(%d) = %d\n", checksum, n, best)
}
