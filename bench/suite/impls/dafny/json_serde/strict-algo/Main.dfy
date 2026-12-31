newtype i32 = x: int | -0x8000_0000 <= x < 0x8000_0000
newtype i64 = x: int | -0x8000_0000_0000_0000 <= x < 0x8000_0000_0000_0000

const FNV_OFFSET: bv64 := 0xCBF29CE484222325
const FNV_PRIME: bv64 := 1099511628211

class ByteBuf {
  var data: array<bv8>
  var len: i32

  constructor(cap: i32) {
    var c := if cap < 64 then 64 else cap;
    data := new bv8[c as nat](_ => 0);
    len := 0;
  }

  method Ensure(extra: i32) {
    var need := len + extra;
    if need > data.Length as i32 {
      var newCap := data.Length as i32 * 2;
      while newCap < need {
        newCap := newCap * 2;
      }
      var nd := new bv8[newCap as nat](_ => 0);
      var i: i32 := 0;
      while i < len {
        nd[i] := data[i];
        i := i + 1;
      }
      data := nd;
    }
  }

  method PushByte(b: bv8) {
    Ensure(1);
    data[len] := b;
    len := len + 1;
  }

  method PushAscii(s: string) {
    var m := |s| as i32;
    Ensure(m);
    var i: i32 := 0;
    while i < m {
      data[len] := (s[i] as int) as bv8;
      len := len + 1;
      i := i + 1;
    }
  }

  method PushBytes(src: array<bv8>, off: i32, count: i32) {
    Ensure(count);
    var i: i32 := 0;
    while i < count {
      data[len] := src[off + i];
      len := len + 1;
      i := i + 1;
    }
  }

  method PushInt(v0: i64) {
    var v := v0;
    if v == 0 {
      PushByte(48);
      return;
    }
    if v < 0 {
      PushByte(45);
      v := -v;
    }
    var tmp := new bv8[24](_ => 0);
    var k: i32 := 0;
    while v > 0 {
      tmp[k] := (48 + (v % 10) as int) as bv8;
      v := v / 10;
      k := k + 1;
    }
    Ensure(k);
    while k > 0 {
      k := k - 1;
      data[len] := tmp[k];
      len := len + 1;
    }
  }
}

datatype JVal =
  | JNull
  | JBool(b: bool)
  | JInt(v: i64)
  | JStr(off: i32, slen: i32)
  | JArr(elems: array<JVal>, count: i32)
  | JObj(keyOffs: array<i32>, keyLens: array<i32>, vals: array<JVal>, count: i32)

class Parser {
  var src: array<bv8>
  var n: i32
  var pos: i32

  constructor(buf: array<bv8>, len: i32) {
    src := buf;
    n := len;
    pos := 0;
  }

  method SkipWs() {
    while pos < n && (src[pos] == 32 || src[pos] == 9 || src[pos] == 10 || src[pos] == 13) {
      pos := pos + 1;
    }
  }

  method ParseStringSlice() returns (off: i32, slen: i32) {
    expect pos < n && src[pos] == 34;
    pos := pos + 1;
    off := pos;
    while pos < n && src[pos] != 34 {
      if src[pos] == 92 {
        pos := pos + 2;
      } else {
        pos := pos + 1;
      }
    }
    expect pos < n && src[pos] == 34;
    slen := pos - off;
    pos := pos + 1;
  }

  method ParseValue() returns (v: JVal) {
    SkipWs();
    expect pos < n;
    var c := src[pos];
    if c == 123 { // '{'
      pos := pos + 1;
      SkipWs();
      var cap: i32 := 4;
      var kOffs := new i32[cap as nat](_ => 0);
      var kLens := new i32[cap as nat](_ => 0);
      var vals := new JVal[cap as nat](_ => JNull);
      var cnt: i32 := 0;
      if pos < n && src[pos] == 125 {
        pos := pos + 1;
        return JObj(kOffs, kLens, vals, 0);
      }
      while true {
        SkipWs();
        var ko, kl := ParseStringSlice();
        SkipWs();
        expect pos < n && src[pos] == 58; // ':'
        pos := pos + 1;
        var valNode := ParseValue();
        if cnt == cap {
          var ncap := cap * 2;
          var nko := new i32[ncap as nat](_ => 0);
          var nkl := new i32[ncap as nat](_ => 0);
          var nv := new JVal[ncap as nat](_ => JNull);
          var i: i32 := 0;
          while i < cnt {
            nko[i] := kOffs[i];
            nkl[i] := kLens[i];
            nv[i] := vals[i];
            i := i + 1;
          }
          kOffs := nko;
          kLens := nkl;
          vals := nv;
          cap := ncap;
        }
        kOffs[cnt] := ko;
        kLens[cnt] := kl;
        vals[cnt] := valNode;
        cnt := cnt + 1;
        SkipWs();
        expect pos < n;
        if src[pos] == 44 { // ','
          pos := pos + 1;
        } else {
          expect src[pos] == 125; // '}'
          pos := pos + 1;
          break;
        }
      }
      return JObj(kOffs, kLens, vals, cnt);
    } else if c == 91 { // '['
      pos := pos + 1;
      SkipWs();
      var cap: i32 := 4;
      var elems := new JVal[cap as nat](_ => JNull);
      var cnt: i32 := 0;
      if pos < n && src[pos] == 93 {
        pos := pos + 1;
        return JArr(elems, 0);
      }
      while true {
        var elem := ParseValue();
        if cnt == cap {
          var ncap := cap * 2;
          var ne := new JVal[ncap as nat](_ => JNull);
          var i: i32 := 0;
          while i < cnt {
            ne[i] := elems[i];
            i := i + 1;
          }
          elems := ne;
          cap := ncap;
        }
        elems[cnt] := elem;
        cnt := cnt + 1;
        SkipWs();
        expect pos < n;
        if src[pos] == 44 { // ','
          pos := pos + 1;
        } else {
          expect src[pos] == 93; // ']'
          pos := pos + 1;
          break;
        }
      }
      return JArr(elems, cnt);
    } else if c == 34 { // '"'
      var so, sl := ParseStringSlice();
      return JStr(so, sl);
    } else if c == 116 { // 't'
      expect pos + 4 <= n && src[pos + 1] == 114 && src[pos + 2] == 117 && src[pos + 3] == 101;
      pos := pos + 4;
      return JBool(true);
    } else if c == 102 { // 'f'
      expect pos + 5 <= n && src[pos + 1] == 97 && src[pos + 2] == 108 && src[pos + 3] == 115 && src[pos + 4] == 101;
      pos := pos + 5;
      return JBool(false);
    } else if c == 110 { // 'n'
      expect pos + 4 <= n && src[pos + 1] == 117 && src[pos + 2] == 108 && src[pos + 3] == 108;
      pos := pos + 4;
      return JNull;
    } else {
      var neg := false;
      if c == 45 {
        neg := true;
        pos := pos + 1;
      }
      expect pos < n && 48 <= src[pos] <= 57;
      var acc: i64 := 0;
      while pos < n && 48 <= src[pos] <= 57 {
        acc := acc * 10 + (src[pos] - 48) as i64;
        pos := pos + 1;
      }
      if neg {
        acc := -acc;
      }
      return JInt(acc);
    }
  }
}

method WalkAst(v: JVal) returns (nodes: i64, intSum: bv64) {
  match v
  case JNull => return 1, 0;
  case JBool(_) => return 1, 0;
  case JStr(_, _) => return 1, 0;
  case JInt(x) => return 1, x as bv64;
  case JArr(elems, cnt) =>
    nodes := 1;
    intSum := 0;
    var i: i32 := 0;
    while i < cnt {
      var cn, cs := WalkAst(elems[i]);
      nodes := nodes + cn;
      intSum := intSum + cs;
      i := i + 1;
    }
  case JObj(_, _, vals, cnt) =>
    nodes := 1;
    intSum := 0;
    var i: i32 := 0;
    while i < cnt {
      var cn, cs := WalkAst(vals[i]);
      nodes := nodes + cn;
      intSum := intSum + cs;
      i := i + 1;
    }
}

method Serialize(v: JVal, src: array<bv8>, out: ByteBuf) {
  match v
  case JNull => out.PushAscii("null");
  case JBool(b) =>
    if b { out.PushAscii("true"); } else { out.PushAscii("false"); }
  case JInt(x) => out.PushInt(x);
  case JStr(off, slen) =>
    out.PushByte(34);
    out.PushBytes(src, off, slen);
    out.PushByte(34);
  case JArr(elems, cnt) =>
    out.PushByte(91);
    var i: i32 := 0;
    while i < cnt {
      if i > 0 { out.PushByte(44); }
      Serialize(elems[i], src, out);
      i := i + 1;
    }
    out.PushByte(93);
  case JObj(kOffs, kLens, vals, cnt) =>
    out.PushByte(123);
    var i: i32 := 0;
    while i < cnt {
      if i > 0 { out.PushByte(44); }
      out.PushByte(34);
      out.PushBytes(src, kOffs[i], kLens[i]);
      out.PushByte(34);
      out.PushByte(58);
      Serialize(vals[i], src, out);
      i := i + 1;
    }
    out.PushByte(125);
}

method GenerateJson(n: i32) returns (buf: ByteBuf) {
  buf := new ByteBuf(n * 128 + 64);
  buf.PushAscii("{\"items\":[");
  var i: i32 := 0;
  while i < n {
    if i > 0 {
      buf.PushByte(44);
    }
    buf.PushAscii("{\"id\":");
    buf.PushInt(i as i64);
    buf.PushAscii(",\"active\":");
    if i % 2 == 0 {
      buf.PushAscii("true");
    } else {
      buf.PushAscii("false");
    }
    buf.PushAscii(",\"name\":\"item_");
    buf.PushInt(i as i64);
    buf.PushAscii("\",\"tags\":[");
    buf.PushInt((i % 7) as i64);
    buf.PushByte(44);
    buf.PushInt(((i + 1) % 7) as i64);
    buf.PushByte(44);
    buf.PushInt(((i + 2) % 7) as i64);
    buf.PushAscii("],\"meta\":{\"score\":");
    var score: i64 := (((i as i64) * 37 + 11) % 10000);
    buf.PushInt(score);
    buf.PushAscii(",\"opt\":");
    if i % 5 == 0 {
      buf.PushAscii("null");
    } else {
      var opt: i64 := (((i as i64) * 17 + 3) % 1000);
      buf.PushInt(opt);
    }
    buf.PushAscii("}}");
    i := i + 1;
  }
  buf.PushAscii("],\"count\":");
  buf.PushInt(n as i64);
  buf.PushByte(125);
}

function ParseInt(s: string, fallback: int): int {
  if |s| == 0 then fallback else ParseIntAux(s, 0, 0, false)
}

function ParseIntAux(s: string, i: nat, acc: int, seen: bool): int
  decreases |s| - i
{
  if i >= |s| then (if seen then acc else 0)
  else if '0' <= s[i] <= '9' then
    ParseIntAux(s, i + 1, acc * 10 + (s[i] as int - '0' as int), true)
  else if seen then acc
  else ParseIntAux(s, i + 1, acc, false)
}

method FormatHex16(v: bv64) returns (out: string) {
  var hex := "0123456789abcdef";
  var s := new char[16];
  var i := 0;
  while i < 16 {
    var shift := (15 - i) * 4;
    var nib := ((v >> shift) & 0xf) as int;
    s[i] := hex[nib];
    i := i + 1;
  }
  out := s[..];
}

method Main(args: seq<string>) {
  var n: i32 := (if |args| > 1 && |args[1]| > 0 then ParseInt(args[1], 50) else 50) as i32;
  var raw := GenerateJson(n);
  var parser := new Parser(raw.data, raw.len);
  var ast := parser.ParseValue();
  parser.SkipWs();
  expect parser.pos == raw.len;

  var nodeCount, intSum := WalkAst(ast);

  var out := new ByteBuf(raw.len);
  Serialize(ast, raw.data, out);

  expect out.len == raw.len;
  var i: i32 := 0;
  var h: bv64 := FNV_OFFSET;
  while i < out.len {
    expect out.data[i] == raw.data[i];
    h := (h ^ (out.data[i] as bv64)) * FNV_PRIME;
    i := i + 1;
  }

  var hexStr := FormatHex16(h);
  print out.len, " ", nodeCount, " ", intSum, " ", hexStr, "\n";
}
