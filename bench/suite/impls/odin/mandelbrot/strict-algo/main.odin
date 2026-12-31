package main

import "core:fmt"
import "core:os"
import "core:strconv"

main :: proc() {
    n := 200
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    inv := 2.0 / f64(n)
    fmt.printf("P4\n%d %d\n", n, n)
    row := make([]byte, (n+7)/8)
    defer delete(row)
    for y in 0..<n {
        ci := f64(y)*inv - 1
        for &b in row { b = 0 }
        for x in 0..<n {
            cr := f64(x)*inv - 1.5
            zr, zi := cr, ci
            inside := true
            for _ in 0..<50 {
                tr, ti := zr*zr, zi*zi
                if tr+ti > 4 {
                    inside = false
                    break
                }
                zi = (zr+zr)*zi + ci
                zr = tr-ti + cr
            }
            if inside { row[x/8] |= 128 >> uint(x%8) }
        }
        os.write(os.stdout, row)
    }
}
