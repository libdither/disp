import Glibc

func apply(_ matrix: [Double], _ input: [Double], _ output: inout [Double]) {
    let n = input.count
    output.withUnsafeMutableBufferPointer { dst in
        dst.update(repeating: 0)
        matrix.withUnsafeBufferPointer { values in
            for i in 0..<n {
                let row = values.baseAddress! + i * n
                var sum = 0.0
                for j in 0..<n { sum += row[j] * input[j] }
                var j = 0
                while j + 1 < n {
                    let pair = SIMD2(row[j], row[j + 1]) * sum
                    dst[j] += pair[0]
                    dst[j + 1] += pair[1]
                    j += 2
                }
                if j < n { dst[j] += row[j] * sum }
            }
        }
    }
}

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 100
var matrix = Array(repeating: 0.0, count: n * n)
for i in 0..<n {
    for j in 0..<n {
        let s = i + j
        matrix[i * n + j] = 1 / Double(s * (s + 1) / 2 + i + 1)
    }
}
var u = Array(repeating: 1.0, count: n)
var v = Array(repeating: 0.0, count: n)
for _ in 0..<10 {
    apply(matrix, u, &v)
    apply(matrix, v, &u)
}
var uv = 0.0, vv = 0.0
for i in u.indices {
    uv += u[i] * v[i]
    vv += v[i] * v[i]
}
_ = withVaList([(uv / vv).squareRoot()]) { vprintf("%.9f\n", $0) }
