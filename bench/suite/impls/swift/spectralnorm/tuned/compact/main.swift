import Glibc

func mul(_ u: [Double], _ transpose: Bool = false) -> [Double] {
    u.indices.map { i in
        var sum = 0.0
        for j in u.indices {
            let s = i + j
            let d = s * (s + 1) / 2 + (transpose ? j : i) + 1
            sum += (1 / Double(d)) * u[j]
        }
        return sum
    }
}

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 100
var u = Array(repeating: 1.0, count: n)
var v = u
for _ in 0..<20 {
    v = u
    u = mul(mul(v), true)
}
var uv = 0.0, vv = 0.0
for i in u.indices {
    uv += u[i] * v[i]
    vv += v[i] * v[i]
}
_ = withVaList([(uv / vv).squareRoot()]) { vprintf("%.9f\n", $0) }
