inductive JVal where
  | jNull
  | jBool (b : Bool)
  | jInt (n : UInt64)
  | jStr (s : String)
  | jArr (xs : Array JVal)
  | jObj (kvs : Array (String × JVal))

instance : Inhabited JVal := ⟨.jNull⟩

@[inline] def pushAscii (buf : ByteArray) (s : String) : ByteArray :=
  let bs := s.toUTF8
  bs.copySlice 0 buf buf.size bs.size false

def pushUInt64Dec (buf0 : ByteArray) (v0 : UInt64) : ByteArray := Id.run do
  if v0 == 0 then
    return buf0.push 48
  let mut digs : Array UInt8 := Array.emptyWithCapacity 20
  let mut v := v0
  while v > 0 do
    digs := digs.push (48 + (v % 10).toUInt8)
    v := v / 10
  let mut buf := buf0
  let mut i := digs.size
  while i > 0 do
    i := i - 1
    buf := buf.push digs[i]!
  return buf

def generateJson (n : Nat) : ByteArray := Id.run do
  let mut buf := ByteArray.emptyWithCapacity (n * 120 + 32)
  buf := pushAscii buf "{\"items\":["
  for i in [0:n] do
    if i > 0 then
      buf := buf.push 44
    let i64 := i.toUInt64
    buf := pushAscii buf "{\"id\":"
    buf := pushUInt64Dec buf i64
    buf := pushAscii buf ",\"active\":"
    buf := pushAscii buf (if i % 2 == 0 then "true" else "false")
    buf := pushAscii buf ",\"name\":\"item_"
    buf := pushUInt64Dec buf i64
    buf := pushAscii buf "\",\"tags\":["
    buf := pushUInt64Dec buf (i64 % 7)
    buf := buf.push 44
    buf := pushUInt64Dec buf ((i64 + 1) % 7)
    buf := buf.push 44
    buf := pushUInt64Dec buf ((i64 + 2) % 7)
    buf := pushAscii buf "],\"meta\":{\"score\":"
    buf := pushUInt64Dec buf ((i64 * 37 + 11) % 10000)
    buf := pushAscii buf ",\"opt\":"
    if i % 5 == 0 then
      buf := pushAscii buf "null"
    else
      buf := pushUInt64Dec buf ((i64 * 17 + 3) % 1000)
    buf := pushAscii buf "}}"
  buf := pushAscii buf "],\"count\":"
  buf := pushUInt64Dec buf n.toUInt64
  buf := buf.push 125
  return buf

@[inline] def skipWs (bs : ByteArray) (pos0 : Nat) : Nat := Id.run do
  let mut pos := pos0
  let sz := bs.size
  while pos < sz do
    let b := bs.get! pos
    if b == 32 || b == 9 || b == 10 || b == 13 then
      pos := pos + 1
    else
      break
  return pos

def parseString (bs : ByteArray) (pos0 : Nat) : Except String (String × Nat) := Id.run do
  let sz := bs.size
  if pos0 >= sz || bs.get! pos0 != 34 then
    return .error "expected '\"'"
  let mut pos := pos0 + 1
  let start := pos
  let mut hasEscape := false
  while pos < sz do
    let b := bs.get! pos
    if b == 34 then
      break
    if b == 92 then
      hasEscape := true
      pos := pos + 2
    else
      pos := pos + 1
  if pos >= sz then
    return .error "unterminated string"
  if !hasEscape then
    let slice := bs.extract start pos
    return .ok (String.fromUTF8! slice, pos + 1)
  let mut out := ByteArray.emptyWithCapacity (pos - start)
  let mut i := start
  while i < pos do
    let b := bs.get! i
    if b == 92 && i + 1 < pos then
      let nxt := bs.get! (i + 1)
      let mapped : UInt8 :=
        if nxt == 110 then 10
        else if nxt == 114 then 13
        else if nxt == 116 then 9
        else nxt
      out := out.push mapped
      i := i + 2
    else
      out := out.push b
      i := i + 1
  return .ok (String.fromUTF8! out, pos + 1)

def parseUInt (bs : ByteArray) (pos0 : Nat) : Except String (UInt64 × Nat) := Id.run do
  let sz := bs.size
  let mut pos := pos0
  if pos >= sz then
    return .error "expected integer"
  let b0 := bs.get! pos
  if b0 < 48 || b0 > 57 then
    return .error "expected digit"
  let mut acc : UInt64 := 0
  while pos < sz do
    let b := bs.get! pos
    if b >= 48 && b <= 57 then
      acc := acc * 10 + (b - 48).toUInt64
      pos := pos + 1
    else
      break
  return .ok (acc, pos)

partial def parseValue (bs : ByteArray) (pos0 : Nat) : Except String (JVal × Nat) := do
  let pos := skipWs bs pos0
  let sz := bs.size
  if pos >= sz then
    throw "unexpected eof"
  let b := bs.get! pos
  if b == 123 then -- '{'
    let mut p := skipWs bs (pos + 1)
    let mut kvs : Array (String × JVal) := #[]
    if p < sz && bs.get! p == 125 then
      return (.jObj kvs, p + 1)
    repeat
      p := skipWs bs p
      let (k, p1) ← parseString bs p
      let p2 := skipWs bs p1
      if p2 >= sz || bs.get! p2 != 58 then
        throw "expected ':'"
      let (v, p3) ← parseValue bs (p2 + 1)
      kvs := kvs.push (k, v)
      let p4 := skipWs bs p3
      if p4 >= sz then
        throw "unterminated object"
      let sep := bs.get! p4
      if sep == 44 then
        p := p4 + 1
      else if sep == 125 then
        return (.jObj kvs, p4 + 1)
      else
        throw "expected ',' or '}'"
  else if b == 91 then -- '['
    let mut p := skipWs bs (pos + 1)
    let mut xs : Array JVal := #[]
    if p < sz && bs.get! p == 93 then
      return (.jArr xs, p + 1)
    repeat
      let (v, p1) ← parseValue bs p
      xs := xs.push v
      let p2 := skipWs bs p1
      if p2 >= sz then
        throw "unterminated array"
      let sep := bs.get! p2
      if sep == 44 then
        p := p2 + 1
      else if sep == 93 then
        return (.jArr xs, p2 + 1)
      else
        throw "expected ',' or ']'"
  else if b == 34 then -- '"'
    let (s, p1) ← parseString bs pos
    return (.jStr s, p1)
  else if b == 116 then -- 'true'
    if pos + 4 <= sz && bs.get! (pos + 1) == 114 && bs.get! (pos + 2) == 117 && bs.get! (pos + 3) == 101 then
      return (.jBool true, pos + 4)
    throw "invalid literal"
  else if b == 102 then -- 'false'
    if pos + 5 <= sz && bs.get! (pos + 1) == 97 && bs.get! (pos + 2) == 108 && bs.get! (pos + 3) == 115 && bs.get! (pos + 4) == 101 then
      return (.jBool false, pos + 5)
    throw "invalid literal"
  else if b == 110 then -- 'null'
    if pos + 4 <= sz && bs.get! (pos + 1) == 117 && bs.get! (pos + 2) == 108 && bs.get! (pos + 3) == 108 then
      return (.jNull, pos + 4)
    throw "invalid literal"
  else
    let (num, p1) ← parseUInt bs pos
    return (.jInt num, p1)

partial def walkAst : JVal → UInt64 × UInt64
  | .jNull => (1, 0)
  | .jBool _ => (1, 0)
  | .jInt v => (1, v)
  | .jStr _ => (1, 0)
  | .jArr xs => Id.run do
      let mut nodes : UInt64 := 1
      let mut sum : UInt64 := 0
      for x in xs do
        let (n, s) := walkAst x
        nodes := nodes + n
        sum := sum + s
      return (nodes, sum)
  | .jObj kvs => Id.run do
      let mut nodes : UInt64 := 1
      let mut sum : UInt64 := 0
      for (_, v) in kvs do
        let (n, s) := walkAst v
        nodes := nodes + n
        sum := sum + s
      return (nodes, sum)

partial def serializeInto (buf0 : ByteArray) : JVal → ByteArray
  | .jNull => pushAscii buf0 "null"
  | .jBool b => pushAscii buf0 (if b then "true" else "false")
  | .jInt v => pushUInt64Dec buf0 v
  | .jStr s =>
      let buf := buf0.push 34
      let buf := pushAscii buf s
      buf.push 34
  | .jArr xs => Id.run do
      let mut buf := buf0.push 91
      for i in [0:xs.size] do
        if i > 0 then
          buf := buf.push 44
        buf := serializeInto buf xs[i]!
      return buf.push 93
  | .jObj kvs => Id.run do
      let mut buf := buf0.push 123
      for i in [0:kvs.size] do
        if i > 0 then
          buf := buf.push 44
        let (k, v) := kvs[i]!
        buf := buf.push 34
        buf := pushAscii buf k
        buf := buf.push 34
        buf := buf.push 58
        buf := serializeInto buf v
      return buf.push 125

def fnv1a64 (bs : ByteArray) : UInt64 := Id.run do
  let mut h : UInt64 := 0xCBF29CE484222325
  let prime : UInt64 := 1099511628211
  for i in [0:bs.size] do
    h := (h ^^^ (bs.get! i).toUInt64) * prime
  return h

def toHex16 (v : UInt64) : String := Id.run do
  let digits := "0123456789abcdef".toUTF8
  let mut out := ByteArray.emptyWithCapacity 16
  for i in [0:16] do
    let shift : UInt64 := (60 - i * 4).toUInt64
    let nib := ((v >>> shift) &&& 0xF).toNat
    out := out.push (digits.get! nib)
  return String.fromUTF8! out

def main (args : List String) : IO Unit := do
  let n : Nat := match args.head? >>= String.toNat? with
    | some v => v
    | none => 50
  let s := generateJson n
  let (ast, endPos) ← match parseValue s 0 with
    | .ok res => pure res
    | .error err => throw (IO.userError err)
  if skipWs s endPos != s.size then
    throw (IO.userError "trailing bytes")
  let (nodes, intSum) := walkAst ast
  let s2 := serializeInto (ByteArray.emptyWithCapacity s.size) ast
  if s2 != s then
    throw (IO.userError "roundtrip mismatch")
  let h := fnv1a64 s2
  IO.println s!"{s2.size} {nodes} {intSum} {toHex16 h}"
