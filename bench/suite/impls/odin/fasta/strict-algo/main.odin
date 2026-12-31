package main

import "core:fmt"
import "core:os"
import "core:strconv"

main :: proc() {
    n := 1000
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    alu := "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGG" +
        "TCAGGAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCG" +
        "GGCGTGGTGGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGG" +
        "AGGCGGAGGTTGCAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTC" +
        "TCAAAAA"
    iub := [?]f64{0.27,0.12,0.12,0.27,0.02,0.02,0.02,0.02,0.02,0.02,0.02,0.02,0.02,0.02,0.02}
    human := [?]f64{0.3029549426680,0.1979883004921,0.1975473066391,0.3015094502008}
    seed := 42
    buf: [65536]byte
    used := 0
    headers := [?]string{">ONE Homo sapiens alu", ">TWO IUB ambiguity codes", ">THREE Homo sapiens frequency"}
    for header, part in headers {
        fmt.println(header)
        prob := part == 1 ? iub[:] : human[:]
        letters := "acgtBDHKMNRSVWY"
        lengths := [3]int{2,3,5}
        length := lengths[part]*n
        for i in 0..<length {
            if part == 0 {
                buf[used] = alu[i%len(alu)]
            } else {
                seed = (seed*3877 + 29573) % 139968
                r := f64(seed)/139968.0
                cum := 0.0
                for p, j in prob {
                    cum += p
                    if r < cum {
                        buf[used] = letters[j]
                        break
                    }
                }
            }
            used += 1
            if i%60 == 59 || i+1 == length {
                buf[used] = '\n'
                used += 1
            }
            if used+2 > len(buf) || i+1 == length {
                os.write(os.stdout, buf[:used])
                used = 0
            }
        }
    }
}
