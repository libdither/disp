func mix(_ value: UInt64) -> UInt64 {
    var x = value
    x = (x ^ (x >> 30)) &* 0xbf58476d1ce4e5b9
    x = (x ^ (x >> 27)) &* 0x94d049bb133111eb
    return x ^ (x >> 31)
}

func combine(_ left: UInt64, _ right: UInt64) -> UInt64 {
    let rotated = (right << 17) | (right >> 47)
    return mix(left ^ rotated ^ 0xd1b54a32d192ed03)
}

final class Tree {
    let hash: UInt64
    let left, right: Tree?

    init(depth: Int, index: UInt64) {
        if depth == 0 {
            left = nil
            right = nil
            hash = mix(index ^ 0x9e3779b97f4a7c15)
        } else {
            let l = Tree(depth: depth - 1, index: index << 1)
            let r = Tree(depth: depth - 1, index: (index << 1) | 1)
            left = l
            right = r
            hash = combine(l.hash, r.hash)
        }
    }

    func verify() -> Int {
        guard let left, let right else { return 1 }
        let l = left.verify()
        let r = right.verify()
        guard l > 0, r > 0, hash == combine(left.hash, right.hash) else { return 0 }
        return 1 + l + r
    }
}

let depth = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 10
let tree = Tree(depth: depth, index: 0)
print(("0000000000000000" + String(tree.hash, radix: 16)).suffix(16), tree.verify())
