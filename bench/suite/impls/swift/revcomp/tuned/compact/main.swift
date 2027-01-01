import Glibc

var table = Array(UInt8.min...UInt8.max)
for (c, base) in zip("ABCDGHKMNRSTUVWY".utf8, "TVGHCDMKNYSAABWR".utf8) {
    table[Int(c)] = base
    table[Int(c) + 32] = base
}
var bases = [UInt8]()
@MainActor func flush() {
    for (i, c) in bases.reversed().enumerated() {
        putchar(Int32(table[Int(c)]))
        if i % 60 == 59 { putchar(10) }
    }
    if bases.count % 60 != 0 { putchar(10) }
    bases.removeAll(keepingCapacity: true)
}

var previous: UInt8 = 10
var header = false
while let c = UInt8(exactly: getchar()) {
    if previous == 10 || (previous == 13 && c != 10) {
        header = c == 62
        if header { flush() }
    }
    if header { putchar(Int32(c)) }
    else if c != 10 && c != 13 { bases.append(c) }
    previous = c
}
flush()
