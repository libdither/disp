struct Integer: Comparable {
    private var words: [UInt32]
    private var negative = false

    init(_ value: UInt32) {
        words = value == 0 ? [] : [value]
    }

    private func smallerMagnitude(than other: Integer) -> Bool {
        if words.count != other.words.count { return words.count < other.words.count }
        return words.reversed().lexicographicallyPrecedes(other.words.reversed())
    }

    static func < (lhs: Integer, rhs: Integer) -> Bool {
        if lhs.negative != rhs.negative { return lhs.negative }
        return lhs.negative ? rhs.smallerMagnitude(than: lhs) : lhs.smallerMagnitude(than: rhs)
    }

    mutating func multiply(_ factor: UInt32) {
        if factor == 0 {
            self = Integer(0)
            return
        }
        var carry: UInt64 = 0
        for i in words.indices {
            let product = UInt64(words[i]) * UInt64(factor) + carry
            words[i] = UInt32(truncatingIfNeeded: product)
            carry = product >> 32
        }
        if carry > 0 { words.append(UInt32(carry)) }
    }

    mutating func add(_ other: Integer, subtract: Bool = false) {
        if other.words.isEmpty { return }
        let sign = other.negative != subtract
        if negative != sign && smallerMagnitude(than: other) {
            var difference = other
            difference.negative = sign
            difference.add(self)
            self = difference
            return
        }
        if words.count < other.words.count {
            words.append(contentsOf: repeatElement(0, count: other.words.count - words.count))
        }
        var carry: Int64 = 0
        for i in words.indices {
            let rhs = i < other.words.count ? Int64(other.words[i]) : 0
            let sum = Int64(words[i]) + (negative == sign ? rhs : -rhs) + carry
            words[i] = UInt32(truncatingIfNeeded: sum)
            carry = sum >> 32
        }
        if carry > 0 { words.append(UInt32(carry)) }
        while words.last == 0 { words.removeLast() }
        if words.isEmpty { negative = false }
    }
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 30
var acc = Integer(0), den = Integer(1), num = Integer(1)
var k: UInt32 = 0
var emitted = 0
var line = ""
while emitted < n {
    k += 1
    let k2 = 2 * k + 1
    acc.add(num)
    acc.add(num)
    acc.multiply(k2)
    den.multiply(k2)
    num.multiply(k)
    if acc < num { continue }

    var remainder = num
    remainder.multiply(3)
    remainder.add(acc)
    var digit: UInt32 = 0
    while remainder >= den {
        remainder.add(den, subtract: true)
        digit += 1
    }
    // The quotient at 4 agrees iff adding num leaves the remainder below den.
    remainder.add(num)
    if remainder >= den { continue }
    line += String(digit)
    emitted += 1
    if line.count == 10 || emitted == n {
        print(line + String(repeating: " ", count: 10 - line.count) + "\t:\(emitted)")
        line = ""
    }
    var eliminated = den
    eliminated.multiply(digit)
    acc.add(eliminated, subtract: true)
    acc.multiply(10)
    num.multiply(10)
}
