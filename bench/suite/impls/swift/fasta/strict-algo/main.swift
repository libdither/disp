import Glibc

func writeOutput(_ bytes: [UInt8]) {
    var remaining = bytes
    while !remaining.isEmpty {
        let n = write(STDOUT_FILENO, remaining, remaining.count)
        if n < 0 && errno == EINTR { continue }
        precondition(n > 0)
        if n == remaining.count { return }
        remaining.removeFirst(n)
    }
}

let alu = Array((
    "GGCCGGGCGCGGTGGCTCACGCCTGTAATCCCAGCACTTTGGGAGGCCGAGGCGGGCGGATCACCTGAGGTCAG" +
    "GAGTTCGAGACCAGCCTGGCCAACATGGTGAAACCCCGTCTCTACTAAAAATACAAAAATTAGCCGGGCGTGGT" +
    "GGCGCGCGCCTGTAATCCCAGCTACTCGGGAGGCTGAGGCAGGAGAATCGCTTGAACCCGGGAGGCGGAGGTTG" +
    "CAGTGAGCCGAGATCGCGCCACTGCACTCCAGCCTGGGCGACAGAGCGAGACTCCGTCTCAAAAA"
).utf8)

func generate(_ n: Int) -> [UInt8] {
    var seed = 42
    var output = [UInt8]()
    output.reserveCapacity(10 * n + 10 * n / 60 + 100)

    func section(_ header: String, _ count: Int, _ base: (Int) -> UInt8) {
        output.append(contentsOf: header.utf8)
        for i in 0..<count {
            output.append(base(i))
            if i % 60 == 59 || i == count - 1 { output.append(10) }
        }
    }

    func random(_ bases: String, _ probabilities: [Double]) -> (Int) -> UInt8 {
        let letters = Array(bases.utf8)
        var sum = 0.0
        let limits = probabilities.map { sum += $0; return sum }
        return { _ in
            seed = (seed * 3877 + 29573) % 139968
            let value = Double(seed) / 139968
            var i = 0
            while value >= limits[i] { i += 1 }
            return letters[i]
        }
    }

    section(">ONE Homo sapiens alu\n", 2 * n) { alu[$0 % alu.count] }
    let iub = [0.27, 0.12, 0.12, 0.27] + Array(repeating: 0.02, count: 11)
    section(">TWO IUB ambiguity codes\n", 3 * n, random("acgtBDHKMNRSVWY", iub))
    let human = [0.3029549426680, 0.1979883004921, 0.1975473066391, 0.3015094502008]
    section(">THREE Homo sapiens frequency\n", 5 * n, random("acgt", human))
    return output
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 1000
writeOutput(generate(n))
