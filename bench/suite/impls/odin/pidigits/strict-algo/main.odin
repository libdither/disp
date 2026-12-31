package main

import "core:fmt"
import "core:os"
import "core:strconv"

import big "core:math/big"

main :: proc() {
    n := 30
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    acc, den, num, t, d3, d4: big.Int
    defer big.destroy(&acc, &den, &num, &t, &d3, &d4)
    big.set(&den, 1)
    big.set(&num, 1)
    k: big.DIGIT
    line: [10]byte
    i := 0
    for i < n {
        k += 1
        big.mul(&t, &num, 2)
        big.add(&acc, &acc, &t)
        big.mul(&acc, &acc, 2*k+1)
        big.mul(&den, &den, 2*k+1)
        big.mul(&num, &num, k)
        if cmp, _ := big.cmp(&acc, &num); cmp < 0 { continue }
        big.mul(&t, &num, 3)
        big.add(&t, &t, &acc)
        big.div(&d3, &t, &den)
        big.add(&t, &t, &num)
        big.div(&d4, &t, &den)
        if cmp, _ := big.cmp(&d3, &d4); cmp != 0 { continue }
        d, _ := big.get_i64(&d3)
        line[i%10] = '0' + byte(d)
        i += 1
        if i%10 == 0 || i == n {
            for j in ((i-1)%10+1)..<10 { line[j] = ' ' }
            fmt.printf("%s\t:%d\n", string(line[:]), i)
        }
        big.mul(&t, &den, &d3)
        big.sub(&acc, &acc, &t)
        big.mul(&acc, &acc, 10)
        big.mul(&num, &num, 10)
    }
}
