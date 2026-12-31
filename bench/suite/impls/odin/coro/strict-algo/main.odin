package main

import "core:fmt"
import "core:os"
import "core:strconv"

Filter :: struct { prime: int, next: ^Filter }

main :: proc() {
    n := 100
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    stages := make([]Filter, n)
    defer delete(stages)
    head: ^Filter
    tail := &head
    count := 0
    for x := 2; count < n; x += 1 {
        stage := head
        for stage != nil && x % stage.prime != 0 { stage = stage.next }
        if stage == nil {
            fmt.println(x)
            stages[count].prime = x
            tail^ = &stages[count]
            tail = &stages[count].next
            count += 1
        }
    }
}
