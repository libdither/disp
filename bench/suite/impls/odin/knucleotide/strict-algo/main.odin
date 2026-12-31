package main

import "core:fmt"
import "core:os"

base :: proc(c: byte) -> byte {
    switch c | 32 {
    case 'a': return 0
    case 'c': return 1
    case 'g': return 2
    case 't': return 3
    }
    return 4
}

frequencies :: proc(counts: []i64, total: i64) {
    letters := "ACGT"
    for _ in counts {
        k := 0
        for c, i in counts {
            if c > counts[k] { k = i }
        }
        pct := (200000*counts[k] + total)/(2*total)
        if len(counts) == 16 { fmt.printf("%c", letters[k/4]) }
        fmt.printf("%c %d.%03d\n", letters[k%4], pct/1000, pct%1000)
        counts[k] = -1
    }
    fmt.println()
}

query :: proc(seq: []byte, pattern: string) {
    k := len(pattern)
    mask := (u64(1) << uint(2*k))-1
    counts := make(map[u64]i64)
    defer delete(counts)
    code: u64
    for b, i in seq {
        code = ((code << 2) | u64(b)) & mask
        if i+1 >= k { counts[code] += 1 }
    }
    key: u64
    for i in 0..<k { key = (key << 2) | u64(base(pattern[i])) }
    fmt.printf("%d\t%s\n", counts[key], pattern)
}

main :: proc() {
    data, err := os.read_entire_file(os.stdin, context.allocator)
    if err != nil { panic("read failed") }
    defer delete(data)
    n := 0
    active := false
    for i := 0; i < len(data); {
        start := i
        for i < len(data) && data[i] != '\n' && data[i] != '\r' { i += 1 }
        line := data[start:i]
        i += 1
        if len(line) > 0 && line[0] == '>' {
            if active { break }
            active = len(line) >= 6 && string(line[:6]) == ">THREE"
        } else if active {
            for c in line {
                if b := base(c); b < 4 {
                    data[n] = b
                    n += 1
                }
            }
        }
    }
    one: [4]i64
    two: [16]i64
    for b, i in data[:n] {
        one[b] += 1
        if i > 0 { two[data[i-1]*4+b] += 1 }
    }
    frequencies(one[:], i64(max(n,1)))
    frequencies(two[:], i64(max(n-1,1)))
    patterns := [?]string{"GGT","GGTA","GGTATT","GGTATTTTAATT","GGTATTTTAATTTATAGT"}
    for pattern in patterns { query(data[:n], pattern) }
}
