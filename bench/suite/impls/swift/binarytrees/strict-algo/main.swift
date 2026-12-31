final class Tree {
    let left, right: Tree?

    init(depth: Int) {
        left = depth == 0 ? nil : Tree(depth: depth - 1)
        right = depth == 0 ? nil : Tree(depth: depth - 1)
    }

    func check() -> Int {
        guard let left, let right else { return 1 }
        return 1 + left.check() + right.check()
    }
}

let maxDepth = max(6, CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 10)
let stretch = Tree(depth: maxDepth + 1).check()
print("stretch tree of depth \(maxDepth + 1)\t check: \(stretch)")
let longLived = Tree(depth: maxDepth)
for depth in stride(from: 4, through: maxDepth, by: 2) {
    let iterations = 1 << (maxDepth - depth + 4)
    var total = 0
    for _ in 0..<iterations {
        total += Tree(depth: depth).check()
    }
    print("\(iterations)\t trees of depth \(depth)\t check: \(total)")
}
print("long lived tree of depth \(maxDepth)\t check: \(longLived.check())")
