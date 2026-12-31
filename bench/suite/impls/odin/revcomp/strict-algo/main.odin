package main

import "core:os"

main :: proc() {
    data, err := os.read_entire_file(os.stdin, context.allocator)
    if err != nil { panic("read failed") }
    defer delete(data)
    from := "ABCDGHKMNRSTUVWYabcdghkmnrstuvwy"
    to := "TVGHCDMKNYSAABWRTVGHCDMKNYSAABWR"
    table: [256]byte
    for &c, i in table { c = byte(i) }
    for i in 0..<len(from) { table[from[i]] = to[i] }
    seq := make([dynamic]byte)
    defer delete(seq)
    out := make([dynamic]byte)
    defer delete(out)
    i := 0
    for {
        if i == len(data) || data[i] == '>' {
            for j := len(seq); j > 0; j -= 1 {
                append(&out, seq[j-1])
                if (len(seq)-j)%60 == 59 || j == 1 { append(&out, '\n') }
            }
            clear(&seq)
            if i == len(data) { break }
        }
        start := i
        for i < len(data) && data[i] != '\r' && data[i] != '\n' { i += 1 }
        end := i
        if i < len(data) && data[i] == '\r' { i += 1 }
        if i < len(data) && data[i] == '\n' { i += 1 }
        if data[start] == '>' {
            append(&out, ..data[start:i])
        } else {
            for c in data[start:end] { append(&seq, table[c]) }
        }
    }
    os.write(os.stdout, out[:])
}
