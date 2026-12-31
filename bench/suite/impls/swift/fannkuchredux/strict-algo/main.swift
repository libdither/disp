let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 7
var order = Array(0..<n)
var count = Array(1...n)
var maximum = 0
var checksum = 0
var sign = 1

permutations: while true {
    var perm = order
    var flips = 0
    while perm[0] != 0 {
        let k = perm[0]
        for i in 0..<((k + 1) / 2) { perm.swapAt(i, k - i) }
        flips += 1
    }
    maximum = max(maximum, flips)
    checksum += sign * flips
    sign = -sign

    var r = 1
    while true {
        if r == n { break permutations }
        let first = order[0]
        for i in 0..<r { order[i] = order[i + 1] }
        order[r] = first
        count[r] -= 1
        if count[r] > 0 { break }
        count[r] = r + 1
        r += 1
    }
}
print(checksum)
print("Pfannkuchen(\(n)) = \(maximum)")
