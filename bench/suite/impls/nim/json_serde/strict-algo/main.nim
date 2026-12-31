import std/[os, strutils]

type
  Kind = enum
    nkNull, nkBool, nkInt, nkString, nkArray, nkObject
  Node = ref object
    case kind: Kind
    of nkNull: discard
    of nkBool: flag: bool
    of nkInt: number: uint64
    of nkString: text: string
    of nkArray: items: seq[Node]
    of nkObject: fields: seq[tuple[key: string, value: Node]]
  Parser = object
    input: string
    pos: int

proc generate(n: int): string =
  result = "{\"items\":["
  for i in 0 ..< n:
    if i > 0: result.add(',')
    result.add("{\"id\":" & $i & ",\"active\":" & $(i mod 2 == 0) & ",\"name\":\"item_" & $i & "\",")
    result.add("\"tags\":[" & $(i mod 7) & "," & $((i + 1) mod 7) & "," & $((i + 2) mod 7) & "],")
    result.add("\"meta\":{\"score\":" & $((i * 37 + 11) mod 10000) & ",\"opt\":")
    result.add(if i mod 5 == 0: "null" else: $((i * 17 + 3) mod 1000))
    result.add("}}")
  result.add("],\"count\":" & $n & "}")

# The generated grammar has unescaped ASCII strings and unsigned integers.
proc take(p: var Parser, c: char): bool =
  if p.input[p.pos] == c:
    inc p.pos
    return true

proc readString(p: var Parser): string =
  if not p.take('"'): quit("expected string")
  let start = p.pos
  while not p.take('"'): inc p.pos
  p.input[start ..< p.pos - 1]

proc parse(p: var Parser): Node =
  case p.input[p.pos]
  of '{':
    inc p.pos
    result = Node(kind: nkObject)
    while not p.take('}'):
      if result.fields.len > 0 and not p.take(','): quit("expected comma")
      let key = p.readString()
      if not p.take(':'): quit("expected colon")
      result.fields.add((key, p.parse()))
  of '[':
    inc p.pos
    result = Node(kind: nkArray)
    while not p.take(']'):
      if result.items.len > 0 and not p.take(','): quit("expected comma")
      result.items.add(p.parse())
  of '"':
    result = Node(kind: nkString, text: p.readString())
  of 't', 'f':
    let flag = p.input[p.pos] == 't'
    p.pos += (if flag: 4 else: 5)
    result = Node(kind: nkBool, flag: flag)
  of 'n':
    p.pos += 4
    result = Node(kind: nkNull)
  else:
    let start = p.pos
    while p.input[p.pos] in Digits: inc p.pos
    result = Node(kind: nkInt, number: parseBiggestUInt(p.input[start ..< p.pos]))

proc walk(node: Node, count: var int, total: var uint64) =
  inc count
  case node.kind
  of nkInt: total += node.number
  of nkArray:
    for child in node.items: walk(child, count, total)
  of nkObject:
    for field in node.fields: walk(field.value, count, total)
  else: discard

proc serialize(node: Node, dst: var string) =
  case node.kind
  of nkNull: dst.add("null")
  of nkBool: dst.add($node.flag)
  of nkInt: dst.add($node.number)
  of nkString: dst.add("\"" & node.text & "\"")
  of nkArray:
    dst.add('[')
    for i, child in node.items:
      if i > 0: dst.add(',')
      serialize(child, dst)
    dst.add(']')
  of nkObject:
    dst.add('{')
    for i, field in node.fields:
      if i > 0: dst.add(',')
      dst.add("\"" & field.key & "\":")
      serialize(field.value, dst)
    dst.add('}')

let n = if paramCount() > 0: parseInt(paramStr(1)) else: 50
var parser = Parser(input: generate(n))
let root = parser.parse()
var count = 0
var total = 0'u64
walk(root, count, total)
var encoded = newStringOfCap(parser.input.len)
serialize(root, encoded)
if encoded != parser.input: quit("roundtrip mismatch")
var digest = 0xcbf29ce484222325'u64
for c in encoded:
  digest = (digest xor uint64(c)) * 1099511628211'u64
echo encoded.len, " ", count, " ", total, " ", digest.toHex(16).toLowerAscii
