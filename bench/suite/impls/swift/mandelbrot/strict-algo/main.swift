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

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 200
let scale = 2.0 / Double(n)
var out = Array("P4\n\(n) \(n)\n".utf8)
out.reserveCapacity(out.count + n * ((n + 7) / 8))
for y in 0..<n {
    let ci = Double(y) * scale - 1.0
    var byte: UInt8 = 0
    for x in 0..<n {
        let cr = Double(x) * scale - 1.5
        var zr = cr, zi = ci
        var inside = true
        for _ in 0..<50 {
            let tr = zr * zr, ti = zi * zi
            if tr + ti > 4.0 {
                inside = false
                break
            }
            zi = (zr + zr) * zi + ci
            zr = tr - ti + cr
        }
        if inside { byte |= 128 >> (x % 8) }
        if x % 8 == 7 || x == n - 1 {
            out.append(byte)
            byte = 0
        }
    }
}
writeOutput(out)
