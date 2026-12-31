let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 7
var perm = Array(0..<n)
var sum = 0, best = 0, sign = 1

@MainActor func visit(_ k: Int) {
    if k > 1 {
        for _ in 0..<k {
            visit(k - 1)
            perm.insert(perm.removeFirst(), at: k - 1)
        }
        return
    }
    var p = perm
    var flips = 0
    while let top = p.first, top > 0 {
        p[0...top].reverse()
        flips += 1
    }
    sum += sign * flips
    sign = -sign
    best = max(best, flips)
}

visit(n)
print(sum)
print("Pfannkuchen(\(n)) = \(best)")
