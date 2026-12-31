package main

import "core:fmt"
import "core:os"

count_variants :: proc(seq: []byte) {
    patterns := [?]string{
      "agggtaaa|tttaccct",
      "[cgt]gggtaaa|tttaccc[acg]",
      "a[act]ggtaaa|tttacc[agt]t",
      "ag[act]gtaaa|tttac[agt]ct",
      "agg[act]taaa|ttta[agt]cct",
      "aggg[acg]aaa|ttt[cgt]ccct",
      "agggt[cgt]aa|tt[acg]accct",
      "agggta[cgt]a|t[acg]taccct",
      "agggtaa[cgt]|[acg]ttaccct",
    }
    // Each alternative is the exact 8-mer or one substitution, mirrored on the reverse strand.
    lookup: [65536]byte
    bases := [2]u16{0b00_10_10_10_11_00_00_00, 0b11_11_11_00_01_01_01_11}
    for key, strand in bases {
        lookup[key] = 1
        for j in 0..<8 {
            shift := uint(2*(strand == 0 ? 7-j : j))
            for change in 1..=3 { lookup[key ~ (u16(change) << shift)] = byte(j+2) }
        }
    }
    counts, next: [10]int
    key: u16
    run := 0
    for c, i in seq {
        b: u16
        switch c | 32 {
        case 'a': b = 0
        case 'c': b = 1
        case 'g': b = 2
        case 't': b = 3
        case: run = 0; continue
        }
        run += 1
        key = (key << 2) | b
        p := lookup[key]
        if run >= 8 && p != 0 && i >= next[p] {
            counts[p] += 1
            next[p] = i+8
        }
    }
    for pattern, i in patterns { fmt.println(pattern, counts[i+1]) }
}

substitute :: proc(src: []byte, dst: ^[dynamic]byte, pass: int) {
    clear(dst)
    for i := 0; i < len(src); {
        tail := string(src[i:])
        switch pass {
        case 0:
            if len(tail) >= 4 && (tail[:4] == "tHaN" || tail[:4] == "tHat") {
                append(dst, "<4>")
                i += 4
                continue
            }
        case 1:
            if len(tail) >= 3 {
                switch tail[:3] {
                case "aND", "caN", "HaD", "HaS", "WaS":
                    append(dst, "<3>")
                    i += 3
                    continue
                }
            }
        case 2:
            if len(tail) >= 2 {
                switch tail[:2] {
                case "aN", "aS", "at", "BY":
                    append(dst, "<2>")
                    i += 2
                    continue
                }
            }
        case 3, 4:
            if src[i] == (pass == 3 ? '<' : '|') {
                stop: byte = pass == 3 ? '>' : '|'
                j := i+1
                for j < len(src) && src[j] != stop { j += 1 }
                if j == len(src) {
                    append(dst, ..src[i:])
                    return
                }
                if pass == 3 || j > i+1 {
                    append(dst, pass == 3 ? byte('|') : byte('-'))
                    i = j+1
                    continue
                }
            }
        }
        append(dst, src[i])
        i += 1
    }
}

main :: proc() {
    data, err := os.read_entire_file(os.stdin, context.allocator)
    if err != nil { panic("read failed") }
    defer delete(data)
    a, b := make([dynamic]byte), make([dynamic]byte)
    defer delete(a)
    defer delete(b)
    start := 0
    for c, i in data {
        if c == '\n' {
            for ch in data[start:i] {
                if ch == '>' { break }
                append(&a, ch)
            }
            start = i+1
        }
    }
    append(&a, ..data[start:])
    count_variants(a[:])
    fmt.printf("\n%d\n%d\n", len(data), len(a))
    for pass in 0..<5 {
        substitute(a[:], &b, pass)
        a, b = b, a
    }
    fmt.println(len(a))
}
