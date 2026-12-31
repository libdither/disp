struct Node {
    var left = 0, right = 0
}

struct Tree {
    let nodes: UnsafeMutableBufferPointer<Node>

    func build(_ depth: Int, at root: Int = 0) -> Int {
        let left = root + 1
        if depth == 0 {
            nodes[root] = Node()
            return left
        }
        let right = build(depth - 1, at: left)
        nodes[root] = Node(left: left, right: right)
        return build(depth - 1, at: right)
    }

    func check(_ index: Int = 0) -> Int {
        let node = nodes[index]
        if node.left == 0 { return 1 }
        return 1 + check(node.left) + check(node.right)
    }
}

func withPool(_ depth: Int, _ body: (Tree) -> Int) -> Int {
    var storage = Array(repeating: Node(), count: (1 << (depth + 1)) - 1)
    return storage.withUnsafeMutableBufferPointer { body(Tree(nodes: $0)) }
}

func total(_ depth: Int, _ count: Int) -> Int {
    withPool(depth) { tree in
        var sum = 0
        for _ in 0..<count {
            _ = tree.build(depth)
            sum += tree.check()
        }
        return sum
    }
}

let n = max(6, Int(CommandLine.arguments.dropFirst().first ?? "") ?? 10)
print("stretch tree of depth \(n + 1)\t check: \(total(n + 1, 1))")
let check = withPool(n) { kept in
    _ = kept.build(n)
    for d in stride(from: 4, through: n, by: 2) {
        let count = 1 << (n + 4 - d)
        print("\(count)\t trees of depth \(d)\t check: \(total(d, count))")
    }
    return kept.check()
}
print("long lived tree of depth \(n)\t check: \(check)")
