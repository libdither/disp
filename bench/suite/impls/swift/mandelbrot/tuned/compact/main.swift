import Glibc

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 200
let step = 2 / Double(n)
print("P4\n\(n) \(n)")
for y in 0..<n {
    var byte = 0
    for x in 0..<n {
        let a = Double(x) * step - 1.5, b = Double(y) * step - 1
        var r = a, i = b
        for k in 1...50 {
            if r*r + i*i > 4 { break }
            if k == 50 { byte |= 128 >> (x % 8) }
            (r, i) = (r*r - i*i + a, (r+r)*i + b)
        }
        if x % 8 == 7 || x == n - 1 {
            putchar(Int32(byte))
            byte = 0
        }
    }
}
