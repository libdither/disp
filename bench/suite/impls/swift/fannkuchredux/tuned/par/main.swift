import Dispatch
import Synchronization

func block(_ n: Int, _ rotation: Int) -> (Int, Int) {
    let limit = n < 3 ? n : n - 1
    var order = Array(rotation..<n) + Array(0..<rotation)
    var count = Array(repeating: 0, count: n)
    var scratch = order
    return scratch.withUnsafeMutableBufferPointer { perm in
        var sum = 0, best = 0, sign = 1
        while n > 0 {
            var k = order[0]
            if k != 0 {
                for i in 1..<n { perm[i] = order[i] }
                var flips = 0
                while k > 0 {
                    let next = perm[k]
                    perm[k] = k
                    var i = 1
                    while i * 2 < k {
                        perm.swapAt(i, k - i)
                        i += 1
                    }
                    k = next
                    flips += 1
                }
                sum += sign * flips
                best = max(best, flips)
            }
            sign = -sign
            var r = 1
            while r < limit {
                let first = order[0]
                for i in 0..<r { order[i] = order[i + 1] }
                order[r] = first
                count[r] += 1
                if count[r] <= r { break }
                count[r] = 0
                r += 1
            }
            if r >= limit { break }
        }
        return (sum, best)
    }
}

let n = Int(CommandLine.arguments.dropFirst().first ?? "") ?? 7
let result = Mutex((0, 0))
// For n >= 3 each rotation starts at an even permutation index.
DispatchQueue.concurrentPerform(iterations: n < 3 ? 1 : n) { rotation in
    let (sum, best) = block(n, rotation)
    result.withLock {
        $0.0 += sum
        $0.1 = max($0.1, best)
    }
}
let (sum, best) = result.withLock { $0 }
print(sum)
print("Pfannkuchen(\(n)) = \(best)")
