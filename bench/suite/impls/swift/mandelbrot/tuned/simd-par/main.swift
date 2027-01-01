import Dispatch
import Glibc

typealias Pair = SIMD2<Double>

func render(_ row: UnsafeMutableBufferPointer<UInt8>, _ y: Int, _ n: Int) {
    let scale = 2 / Double(n)
    let ci = Pair(repeating: Double(y) * scale - 1)
    for x in stride(from: 0, to: n, by: 2) {
        let cr = Pair(Double(x), Double(x + 1)) * scale - 1.5
        var zr = cr, zi = ci
        var mask = x + 1 < n ? 3 : 2
        for _ in 0..<50 {
            let tr = zr * zr, ti = zi * zi
            let radius = tr + ti
            if radius[0] > 4 { mask &= 1 }
            if radius[1] > 4 { mask &= 2 }
            if mask == 0 { break }
            zi = (zr + zr) * zi + ci
            zr = tr - ti + cr
        }
        row[x / 8] |= UInt8(mask << (6 - x % 8))
    }
}

// Each worker owns a disjoint row until concurrentPerform returns.
struct Rows: @unchecked Sendable {
    let data: UnsafeMutableBufferPointer<UInt8>
    let width: Int

    subscript(y: Int) -> UnsafeMutableBufferPointer<UInt8> {
        .init(rebasing: data[y * width..<(y + 1) * width])
    }
}

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 200
let width = (n + 7) / 8
var image = Array("P4\n\(n) \(n)\n".utf8)
let start = image.count
image += Array(repeating: 0, count: width * n)
image.withUnsafeMutableBufferPointer { bytes in
    let rows = Rows(data: .init(rebasing: bytes[start...]), width: width)
    let workers = min(n, 6)
    DispatchQueue.concurrentPerform(iterations: workers) { first in
        for y in stride(from: first, to: n, by: workers) {
            render(rows[y], y, n)
        }
    }
    var offset = 0
    while offset < bytes.count {
        let size = write(1, bytes.baseAddress! + offset, bytes.count - offset)
        if size < 0 && errno == EINTR { continue }
        precondition(size > 0)
        offset += size
    }
}
