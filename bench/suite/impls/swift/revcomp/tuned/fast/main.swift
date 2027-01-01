import Glibc

func output(_ bytes: [UInt8], _ count: Int) {
    bytes.withUnsafeBytes { data in
        var offset = 0
        while offset < count {
            let size = write(1, data.baseAddress! + offset, count - offset)
            if size < 0 && errno == EINTR { continue }
            precondition(size > 0)
            offset += size
        }
    }
}

func convert(_ data: UnsafeBufferPointer<UInt8>) {
    var table = Array(UInt8.min...UInt8.max)
    for (c, base) in zip("ABCDGHKMNRSTUVWY".utf8, "TVGHCDMKNYSAABWR".utf8) {
        table[Int(c)] = base
        table[Int(c) + 32] = base
    }
    var buffer = Array(repeating: UInt8(0), count: 61 * 1024)
    func emit(_ start: Int, _ end: Int) {
        var i = end, used = 0
        while i > start {
            i -= 1
            let c = data[i]
            if c == 10 || c == 13 { continue }
            buffer[used] = table[Int(c)]
            used += 1
            if used % 61 == 60 {
                buffer[used] = 10
                used += 1
                if used == buffer.count {
                    output(buffer, used)
                    used = 0
                }
            }
        }
        if used % 61 != 0 {
            buffer[used] = 10
            used += 1
        }
        output(buffer, used)
    }
    var start = 0, offset = 0
    while offset < data.count {
        let base = data.baseAddress!
        guard let found = memchr(base + offset, 62, data.count - offset) else { break }
        let i = UnsafeRawPointer(base).distance(to: UnsafeRawPointer(found))
        offset = i + 1
        if i > 0 && data[i - 1] != 10 && data[i - 1] != 13 { continue }
        emit(start, i)
        while offset < data.count && data[offset] != 10 && data[offset] != 13 { offset += 1 }
        if offset < data.count && data[offset] == 13 { offset += 1 }
        if offset < data.count && data[offset] == 10 { offset += 1 }
        output(Array(data[i..<offset]), offset - i)
        start = offset
    }
    emit(start, data.count)
}

var input = [UInt8]()
var chunk = Array(repeating: UInt8(0), count: 65536)
while true {
    let n = read(0, &chunk, chunk.count)
    if n < 0 && errno == EINTR { continue }
    precondition(n >= 0)
    if n == 0 { break }
    input.append(contentsOf: chunk.prefix(n))
}
input.withUnsafeBufferPointer(convert)
