func generate(_ n: Int) -> [UInt8] {
    var text = #"{"items":["#
    for i in 0..<n {
        if i > 0 { text.append(",") }
        let opt = i % 5 == 0 ? "null" : String((i * 17 + 3) % 1000)
        let score = (i * 37 + 11) % 10000
        text += #"{"id":\#(i),"active":\#(i % 2 == 0),"name":"item_\#(i)","#
        text += #""tags":[\#(i % 7),\#((i + 1) % 7),\#((i + 2) % 7)],"#
        text += #""meta":{"score":\#(score),"opt":\#(opt)}}"#
    }
    text += #"],"count":\#(n)}"#
    return Array(text.utf8)
}

enum Value {
    case null
    case bool(Bool)
    case integer(UInt64)
    case string(String)
    case array([Value])
    case object([(String, Value)])

    func walk(nodes: inout Int, sum: inout UInt64) {
        nodes += 1
        switch self {
        case .integer(let x): sum &+= x
        case .array(let items):
            for item in items { item.walk(nodes: &nodes, sum: &sum) }
        case .object(let pairs):
            for (_, item) in pairs { item.walk(nodes: &nodes, sum: &sum) }
        default: break
        }
    }

    func serialize(into text: inout String) {
        switch self {
        case .null: text += "null"
        case .bool(let b): text += String(b)
        case .integer(let x): text += String(x)
        case .string(let s): text += "\"\(s)\""
        case .array(let items):
            text += "["
            for (i, item) in items.enumerated() {
                if i != 0 { text += "," }
                item.serialize(into: &text)
            }
            text += "]"
        case .object(let pairs):
            text += "{"
            for (i, pair) in pairs.enumerated() {
                if i != 0 { text += "," }
                text += "\"\(pair.0)\":"
                pair.1.serialize(into: &text)
            }
            text += "}"
        }
    }
}

/// Compact input with unescaped ASCII strings and unsigned integers.
struct Parser {
    let bytes: [UInt8]
    var pos = 0

    mutating func expect(_ token: String) {
        precondition(bytes[pos...].starts(with: token.utf8))
        pos += token.utf8.count
    }

    mutating func quoted() -> String {
        expect("\"")
        let start = pos
        while bytes[pos] != 34 { pos += 1 }
        let s = String(decoding: bytes[start..<pos], as: UTF8.self)
        pos += 1
        return s
    }

    mutating func value() -> Value {
        switch bytes[pos] {
        case 34: return .string(quoted())
        case 110: expect("null"); return .null
        case 116: expect("true"); return .bool(true)
        case 102: expect("false"); return .bool(false)
        case 91:
            pos += 1
            var items = [Value]()
            while bytes[pos] != 93 {
                if !items.isEmpty { expect(",") }
                items.append(value())
            }
            pos += 1
            return .array(items)
        case 123:
            pos += 1
            var pairs = [(String, Value)]()
            while bytes[pos] != 125 {
                if !pairs.isEmpty { expect(",") }
                let key = quoted()
                expect(":")
                pairs.append((key, value()))
            }
            pos += 1
            return .object(pairs)
        case 48...57:
            var x: UInt64 = 0
            while pos < bytes.count && (48...57).contains(bytes[pos]) {
                x = x * 10 + UInt64(bytes[pos] - 48)
                pos += 1
            }
            return .integer(x)
        default: fatalError("unexpected token")
        }
    }
}

let n = CommandLine.arguments.dropFirst().first.flatMap(Int.init) ?? 50
let input = generate(n)
var parser = Parser(bytes: input)
let root = parser.value()
precondition(parser.pos == input.count)
var nodes = 0
var sum: UInt64 = 0
root.walk(nodes: &nodes, sum: &sum)
var output = ""
root.serialize(into: &output)
precondition(output.utf8.elementsEqual(input))
var hash: UInt64 = 0xcbf29ce484222325
for c in output.utf8 { hash = (hash ^ UInt64(c)) &* 1099511628211 }
let hex = ("0000000000000000" + String(hash, radix: 16)).suffix(16)
print(output.utf8.count, nodes, sum, hex)
