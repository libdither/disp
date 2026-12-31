let alu = Array((
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
).utf8)

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 1000
var seed = 42

@MainActor func emit(_ count: Int, _ bases: [UInt8], _ odds: [Double] = []) {
    for start in stride(from: 0, to: count, by: 60) {
        let line = (start..<min(start + 60, count)).map { i -> UInt8 in
            if odds.isEmpty { return bases[i % bases.count] }
            seed = (seed * 3877 + 29573) % 139968
            var r = Double(seed) / 139968
            for (j, p) in odds.enumerated() {
                if r < p { return bases[j] }
                r -= p
            }
            return bases.last!
        }
        print(String(decoding: line, as: UTF8.self))
    }
}

print(">ONE Homo sapiens alu")
emit(2 * n, alu)
print(">TWO IUB ambiguity codes")
emit(3 * n, Array("acgtBDHKMNRSVWY".utf8), [0.27, 0.12, 0.12, 0.27] + Array(repeating: 0.02, count: 10))
print(">THREE Homo sapiens frequency")
emit(5 * n, Array("acgt".utf8), [0.302954942668, 0.1979883004921, 0.1975473066391])
