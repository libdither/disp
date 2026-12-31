package main

import "core:fmt"
import "core:os"
import "core:strconv"
import "core:strings"

Kind :: enum { Null, Bool, Int, Str, Arr, Obj }
Node :: struct {
    kind: Kind,
    key, text: string,
    value: u64,
    children: [dynamic]Node,
}

quoted :: proc(s: string, pos: ^int) -> string {
    if s[pos^] != '"' { panic("expected string") }
    pos^ += 1
    start := pos^
    for s[pos^] != '"' { pos^ += 1 }
    pos^ += 1
    return s[start:pos^-1]
}

// The generated grammar has unescaped ASCII strings and unsigned integers.
parse :: proc(s: string, pos: ^int) -> Node {
    c := s[pos^]
    switch c {
    case '{', '[':
        obj := c == '{'
        end: byte = obj ? '}' : ']'
        node := Node{kind = obj ? Kind.Obj : Kind.Arr}
        pos^ += 1
        for s[pos^] != end {
            if len(node.children) != 0 {
                if s[pos^] != ',' { panic("expected comma") }
                pos^ += 1
            }
            key: string
            if obj {
                key = quoted(s, pos)
                if s[pos^] != ':' { panic("expected colon") }
                pos^ += 1
            }
            child := parse(s, pos)
            child.key = key
            append(&node.children, child)
        }
        pos^ += 1
        return node
    case '"': return Node{kind = .Str, text = quoted(s, pos)}
    case 'n', 't', 'f':
        pos^ += c == 'f' ? 5 : 4
        if c == 'n' { return Node{kind = .Null} }
        return Node{kind = .Bool, value = u64(c == 't')}
    case:
        if c < '0' || c > '9' { panic("expected number") }
        x: u64
        for s[pos^] >= '0' && s[pos^] <= '9' {
            x = x*10 + u64(s[pos^]-'0')
            pos^ += 1
        }
        return Node{kind = .Int, value = x}
    }
    unreachable()
}

walk :: proc(node: Node, count, sum: ^u64) {
    count^ += 1
    if node.kind == .Int { sum^ += node.value }
    for child in node.children { walk(child, count, sum) }
}

serialize :: proc(node: Node, out: ^strings.Builder) {
    switch node.kind {
    case .Null: strings.write_string(out, "null")
    case .Bool: strings.write_string(out, node.value == 1 ? "true" : "false")
    case .Int: fmt.sbprint(out, node.value)
    case .Str: fmt.sbprintf(out, "\"%s\"", node.text)
    case .Arr, .Obj:
        obj := node.kind == .Obj
        strings.write_byte(out, obj ? '{' : '[')
        for child, i in node.children {
            if i > 0 { strings.write_byte(out, ',') }
            if obj { fmt.sbprintf(out, "\"%s\":", child.key) }
            serialize(child, out)
        }
        strings.write_byte(out, obj ? '}' : ']')
        delete(node.children)
    }
}

main :: proc() {
    n := 50
    if len(os.args) > 1 { n, _ = strconv.parse_int(os.args[1], 10) }
    raw, out := strings.builder_make(), strings.builder_make()
    defer strings.builder_destroy(&raw)
    defer strings.builder_destroy(&out)
    strings.write_string(&raw, "{\"items\":[")
    for i in 0..<n {
        if i > 0 { strings.write_byte(&raw, ',') }
        strings.write_byte(&raw, '{')
        fmt.sbprintf(&raw, "\"id\":%d,\"active\":%s,\"name\":\"item_%d\",", i, i%2 == 0 ? "true" : "false", i)
        fmt.sbprintf(&raw, "\"tags\":[%d,%d,%d],\"meta\":", i%7, (i+1)%7, (i+2)%7)
        strings.write_byte(&raw, '{')
        fmt.sbprintf(&raw, "\"score\":%d,\"opt\":", (i*37+11)%10000)
        if i%5 == 0 { strings.write_string(&raw, "null") } else { fmt.sbprint(&raw, (i*17+3)%1000) }
        strings.write_string(&raw, "}}")
    }
    fmt.sbprintf(&raw, "],\"count\":%d", n)
    strings.write_byte(&raw, '}')
    s := strings.to_string(raw)
    pos: int
    root := parse(s, &pos)
    count, sum: u64
    walk(root, &count, &sum)
    serialize(root, &out)
    result := strings.to_string(out)
    if result != s || pos != len(s) { os.exit(1) }
    hash := u64(0xcbf29ce484222325)
    for i in 0..<len(result) { hash = (hash ~ u64(result[i])) * 1099511628211 }
    fmt.printf("%d %d %d %016x\n", len(result), count, sum, hash)
}
