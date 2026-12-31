import Glibc

func readInput() -> [UInt8] {
    var bytes = [UInt8]()
    var buffer = [UInt8](repeating: 0, count: 65536)
    while true {
        let n = read(STDIN_FILENO, &buffer, buffer.count)
        if n < 0 && errno == EINTR { continue }
        precondition(n >= 0)
        if n == 0 { return bytes }
        bytes.append(contentsOf: buffer.prefix(n))
    }
}

func writeOutput(_ bytes: [UInt8]) {
    var remaining = bytes
    while !remaining.isEmpty {
        let n = write(STDOUT_FILENO, remaining, remaining.count)
        if n < 0 && errno == EINTR { continue }
        precondition(n > 0)
        if n == remaining.count { return }
        remaining.removeFirst(n)
    }
}

func reverseComplement(_ input: [UInt8]) -> [UInt8] {
    var table = Array(UInt8.min...UInt8.max)
    for (c, base) in zip("ABCDGHKMNRSTUVWY".utf8, "TVGHCDMKNYSAABWR".utf8) {
        table[Int(c)] = base
        table[Int(c) + 32] = base
    }
    var output = [UInt8]()
    output.reserveCapacity(input.count + input.count / 60 + 2)
    var start = 0
    func flush(_ end: Int) {
        var col = 0
        for c in input[start..<end].reversed() where c != 10 && c != 13 {
            output.append(table[Int(c)])
            col += 1
            if col == 60 {
                output.append(10)
                col = 0
            }
        }
        if col != 0 { output.append(10) }
    }

    var i = 0
    while i < input.count {
        let line = i
        while i < input.count && input[i] != 10 && input[i] != 13 { i += 1 }
        if i < input.count && input[i] == 13 { i += 1 }
        if i < input.count && input[i] == 10 { i += 1 }
        if input[line] == 62 {
            flush(line)
            output.append(contentsOf: input[line..<i])
            start = i
        }
    }
    flush(input.count)
    return output
}

writeOutput(reverseComplement(readInput()))
