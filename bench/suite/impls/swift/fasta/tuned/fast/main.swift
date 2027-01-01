import Glibc

let alu = Array((
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
).utf8)

func output(_ bytes: [UInt8], _ count: Int) {
    bytes.withUnsafeBytes { data in
        var offset = 0
        while offset < count {
            let size = write(1, data.baseAddress! + offset, count - offset)
            if size < 0 && errno == EINTR { continue }
            precondition(size > 0)
            offset += size
        }
    }
}

func section(_ header: String, _ count: Int, _ base: (Int) -> UInt8) {
    let title = Array((header + "\n").utf8)
    output(title, title.count)
    var buffer = Array(repeating: UInt8(0), count: 61 * 1024)
    var used = 0
    for start in stride(from: 0, to: count, by: 60) {
        for i in start..<min(start + 60, count) {
            buffer[used] = base(i)
            used += 1
        }
        buffer[used] = 10
        used += 1
        if used == buffer.count {
            output(buffer, used)
            used = 0
        }
    }
    output(buffer, used)
}

func random(_ header: String, _ count: Int, _ seed: inout Int, _ bases: String, _ odds: [Double]) {
    var table = Array(repeating: UInt8(0), count: 139968)
    var total = 0.0, index = 0
    for (base, p) in zip(bases.utf8, odds) {
        total += p
        while index < table.count && Double(index) / 139968 < total {
            table[index] = base
            index += 1
        }
    }
    section(header, count) { _ in
        seed = (seed * 3877 + 29573) % 139968
        return table[seed]
    }
}

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 1000
var seed = 42
section(">ONE Homo sapiens alu", 2 * n) { alu[$0 % alu.count] }
random(">TWO IUB ambiguity codes", 3 * n, &seed, "acgtBDHKMNRSVWY",
       [0.27, 0.12, 0.12, 0.27] + Array(repeating: 0.02, count: 11))
random(">THREE Homo sapiens frequency", 5 * n, &seed, "acgt",
       [0.302954942668, 0.1979883004921, 0.1975473066391, 0.3015094502008])
