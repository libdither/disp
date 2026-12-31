final class Filter {
    let prime: Int
    var next: Filter?

    init(_ prime: Int) { self.prime = prime }
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 100
var head: Filter?
var tail: Filter?
var candidate = 2
var found = 0
candidates: while found < n {
    let x = candidate
    candidate += 1
    var current = head
    while let stage = current {
        if x % stage.prime == 0 { continue candidates }
        current = stage.next
    }
    print(x)
    let stage = Filter(x)
    if head == nil { head = stage }
    tail?.next = stage
    tail = stage
    found += 1
}
