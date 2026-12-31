struct Cache {
    var values = [UInt64?](repeating: nil, count: 512)
    var prev = [Int](repeating: -1, count: 512)
    var next = [Int](repeating: -1, count: 512)
    var head = -1, tail = -1, size = 0
    var hits = 0, misses = 0, evictions = 0
    var checksum: UInt64 = 0xcbf29ce484222325

    mutating func mix(_ value: UInt64) {
        checksum = (checksum ^ value) &* 1099511628211
    }

    mutating func detach(_ k: Int) {
        let p = prev[k], n = next[k]
        if p < 0 { head = n } else { next[p] = n }
        if n < 0 { tail = p } else { prev[n] = p }
    }

    mutating func prepend(_ k: Int) {
        prev[k] = -1
        next[k] = head
        if head < 0 { tail = k } else { prev[head] = k }
        head = k
    }

    mutating func get(_ k: Int) {
        if let value = values[k] {
            hits += 1
            detach(k)
            prepend(k)
            mix(value)
        } else {
            misses += 1
            mix(UInt64(k + 1))
        }
    }

    mutating func put(_ k: Int, _ value: UInt64) {
        if values[k] != nil {
            detach(k)
        } else if size == 256 {
            values[tail] = nil
            detach(tail)
            evictions += 1
        } else {
            size += 1
        }
        values[k] = value
        prepend(k)
    }
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 2000
var cache = Cache()
var state: UInt64 = 0x123456789abcdef0
for step in 0..<n {
    state = state &* 6364136223846793005 &+ 1442695040888963407
    let key = Int((state >> 16) & 511)
    if (state >> 32) % 10 < 6 {
        cache.get(key)
    } else {
        cache.put(key, ((state >> 8) ^ UInt64(step)) & 0xffffffff)
    }
}
var k = cache.head
while k >= 0 {
    cache.mix((UInt64(k) << 32) | cache.values[k]!)
    k = cache.next[k]
}
let hex = ("0000000000000000" + String(cache.checksum, radix: 16)).suffix(16)
print(cache.hits, cache.misses, cache.evictions, cache.size, hex)
