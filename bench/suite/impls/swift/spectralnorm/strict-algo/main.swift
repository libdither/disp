import Glibc

func printFixed(_ value: Double) {
    var buffer = [CChar](repeating: 0, count: 64)
    let length = withVaList([value]) { vsnprintf(&buffer, 64, "%.9f", $0) }
    precondition(length > 0 && length < buffer.count)
    print(String(decoding: buffer.prefix(Int(length)).map { UInt8(bitPattern: $0) }, as: UTF8.self))
}

func multiply(_ u: [Double], into out: inout [Double], transpose: Bool) {
    for i in u.indices {
        var sum = 0.0
        for j in u.indices {
            let ij = i + j
            let denominator = ij * (ij + 1) / 2 + (transpose ? j : i) + 1
            sum += (1.0 / Double(denominator)) * u[j]
        }
        out[i] = sum
    }
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 100
var u = [Double](repeating: 1, count: n)
var v = [Double](repeating: 0, count: n)
var tmp = v
for _ in 0..<10 {
    multiply(u, into: &tmp, transpose: false)
    multiply(tmp, into: &v, transpose: true)
    multiply(v, into: &tmp, transpose: false)
    multiply(tmp, into: &u, transpose: true)
}

var vBv = 0.0
var vv = 0.0
for i in 0..<n {
    vBv += u[i] * v[i]
    vv += v[i] * v[i]
}
printFixed((vBv / vv).squareRoot())
