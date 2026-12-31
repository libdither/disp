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

let bases = Array("ACGT".utf8)
let codes: [UInt8] = {
    var table = [UInt8](repeating: 4, count: 256)
    for (i, c) in bases.enumerated() {
        table[Int(c)] = UInt8(i)
        table[Int(c) + 32] = UInt8(i)
    }
    return table
}()

func extract(_ input: [UInt8]) -> [UInt8] {
    var collecting = false
    var seq = [UInt8]()
    for line in input.split(whereSeparator: { $0 == 10 || $0 == 13 }) {
        if line.first == 62 {
            if collecting { break }
            collecting = line.starts(with: ">THREE".utf8)
        } else if collecting {
            var trimmed = line
            while let c = trimmed.first, c <= 32 { trimmed.removeFirst() }
            while let c = trimmed.last, c <= 32 { trimmed.removeLast() }
            for c in trimmed { seq.append(codes[Int(c)]) }
        }
    }
    return seq
}

func frequency(_ counts: [Int], total: Int) {
    let keys = counts.indices.sorted { i, j in
        counts[i] == counts[j] ? i < j : counts[i] > counts[j]
    }
    let t = max(1, total)
    for k in keys {
        let key = counts.count == 4 ? [bases[k]] : [bases[k >> 2], bases[k & 3]]
        let pct = (200000 * counts[k] + t) / (2 * t)
        let fraction = String(1000 + pct % 1000).suffix(3)
        print(String(decoding: key, as: UTF8.self), "\(pct / 1000).\(fraction)")
    }
    print()
}

func count(_ seq: [UInt8], query: String) -> Int {
    let k = query.utf8.count
    let mask = (UInt64(1) << (2 * k)) - 1
    var table = [UInt64: Int]()
    var key: UInt64 = 0
    var valid = 0
    for c in seq {
        if c == 4 {
            valid = 0
            key = 0
            continue
        }
        key = ((key << 2) | UInt64(c)) & mask
        valid += 1
        if valid >= k { table[key, default: 0] += 1 }
    }
    let target = query.utf8.reduce(UInt64(0)) { ($0 << 2) | UInt64(codes[Int($1)]) }
    return table[target, default: 0]
}

let seq = extract(readInput())
var singles = [Int](repeating: 0, count: 4)
var pairs = [Int](repeating: 0, count: 16)
for i in seq.indices where seq[i] != 4 {
    singles[Int(seq[i])] += 1
    if i > 0 && seq[i - 1] != 4 {
        pairs[Int(seq[i - 1]) * 4 + Int(seq[i])] += 1
    }
}
frequency(singles, total: seq.count)
frequency(pairs, total: seq.count - 1)
for q in ["GGT", "GGTA", "GGTATT", "GGTATTTTAATT", "GGTATTTTAATTTATAGT"] {
    print("\(count(seq, query: q))\t\(q)")
}
