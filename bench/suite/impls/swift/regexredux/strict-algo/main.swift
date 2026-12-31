import Glibc

func readInput() -> [UInt8] {
    var bytes = [UInt8]()
    var buffer = [UInt8](repeating: 0, count: 65536)
    while true {
        let n = read(STDIN_FILENO, &buffer, buffer.count)
        if n < 0 && errno == EINTR { continue }
        precondition(n >= 0)
        if n == 0 { return bytes }
        bytes.append(contentsOf: buffer.prefix(n))
    }
}

let variants = [
    "agggtaaa|tttaccct",
    "[cgt]gggtaaa|tttaccc[acg]",
    "a[act]ggtaaa|tttacc[agt]t",
    "ag[act]gtaaa|tttac[agt]ct",
    "agg[act]taaa|ttta[agt]cct",
    "aggg[acg]aaa|ttt[cgt]ccct",
    "agggt[cgt]aa|tt[acg]accct",
    "agggta[cgt]a|t[acg]taccct",
    "agggtaa[cgt]|[acg]ttaccct",
]

func strip(_ input: [UInt8]) -> [UInt8] {
    var seq = [UInt8]()
    seq.reserveCapacity(input.count)
    var i = 0
    while i < input.count {
        if input[i] == 62 {
            guard let end = input[i...].firstIndex(of: 10) else {
                seq.append(contentsOf: input[i...])
                break
            }
            i = end + 1
        } else {
            if input[i] != 10 { seq.append(input[i]) }
            i += 1
        }
    }
    return seq
}

func countVariants(_ seq: [UInt8]) -> [Int] {
    var codes = [Int](repeating: -1, count: 256)
    for (i, c) in "ACGT".utf8.enumerated() {
        codes[Int(c)] = i
        codes[Int(c) + 32] = i
    }
    // Each alternative is a stem or a mutation at exactly one position.
    var lookup = [Int8](repeating: -1, count: 65536)
    for (reverse, stem) in ["agggtaaa", "tttaccct"].enumerated() {
        let key = stem.utf8.reduce(0) { ($0 << 2) | codes[Int($1)] }
        lookup[key] = 0
        for i in 0..<8 {
            for delta in 1...3 {
                lookup[key ^ (delta << (2 * i))] = Int8(reverse == 0 ? 8 - i : i + 1)
            }
        }
    }
    var counts = [Int](repeating: 0, count: variants.count)
    var nextEnd = [Int](repeating: 7, count: variants.count)
    var key = 0, valid = 0
    for (i, c) in seq.enumerated() {
        let code = codes[Int(c)]
        if code < 0 {
            valid = 0
            key = 0
            continue
        }
        key = ((key << 2) | code) & 0xffff
        valid += 1
        let match = Int(lookup[key])
        if valid >= 8 && match >= 0 && i >= nextEnd[match] {
            counts[match] += 1
            nextEnd[match] = i + 8
        }
    }
    return counts
}

func substitute(_ src: [UInt8], into dst: inout [UInt8], words: [String], replacement: String) {
    let patterns = words.map { Array($0.utf8) }
    let bytes = Array(replacement.utf8)
    dst.removeAll(keepingCapacity: true)
    var i = 0
    while i < src.count {
        if let word = patterns.first(where: { src[i...].starts(with: $0) }) {
            dst.append(contentsOf: bytes)
            i += word.count
        } else {
            dst.append(src[i])
            i += 1
        }
    }
}

func delimiters(_ src: [UInt8], into dst: inout [UInt8], open: UInt8, close: UInt8, replacement: UInt8) {
    dst.removeAll(keepingCapacity: true)
    var i = 0
    while i < src.count {
        if src[i] == open {
            guard let end = src[(i + 1)...].firstIndex(of: close) else {
                dst.append(contentsOf: src[i...])
                break
            }
            if open != close || end > i + 1 {
                dst.append(replacement)
                i = end + 1
                continue
            }
        }
        dst.append(src[i])
        i += 1
    }
}

let input = readInput()
var a = strip(input)
let cleaned = a.count
let counts = countVariants(a)
for i in variants.indices { print(variants[i], counts[i]) }
var b = [UInt8]()
b.reserveCapacity(cleaned + cleaned / 2)
substitute(a, into: &b, words: ["tHaN", "tHat"], replacement: "<4>")
substitute(b, into: &a, words: ["aND", "caN", "HaD", "HaS", "WaS"], replacement: "<3>")
substitute(a, into: &b, words: ["aN", "aS", "at", "BY"], replacement: "<2>")
delimiters(b, into: &a, open: 60, close: 62, replacement: 124)
delimiters(a, into: &b, open: 124, close: 124, replacement: 45)
print("\n\(input.count)\n\(cleaned)\n\(b.count)")
