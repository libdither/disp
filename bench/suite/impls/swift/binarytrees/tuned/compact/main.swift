struct Tree {
    let nodes: [Tree]

    init(_ d: Int) {
        nodes = d == 0 ? [] : [Tree(d - 1), Tree(d - 1)]
    }

    var check: Int { nodes.reduce(1) { $0 + $1.check } }
}

let n = max(6, Int(CommandLine.arguments.dropFirst().first ?? "") ?? 10)
print("stretch tree of depth \(n + 1)\t check: \(Tree(n + 1).check)")
let tree = Tree(n)
for d in stride(from: 4, through: n, by: 2) {
    let count = 1 << (n + 4 - d)
    var total = 0
    for _ in 0..<count { total += Tree(d).check }
    print("\(count)\t trees of depth \(d)\t check: \(total)")
}
print("long lived tree of depth \(n)\t check: \(tree.check)")
