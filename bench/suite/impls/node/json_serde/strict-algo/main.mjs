const TAG_NULL = 0;
const TAG_BOOL = 1;
const TAG_INT = 2;
const TAG_STR = 3;
const TAG_ARR = 4;
const TAG_OBJ = 5;

class JsonNode {
  constructor(tag, val, keys) {
    this.tag = tag;
    this.val = val;
    this.keys = keys;
  }
}

const NULL_NODE = new JsonNode(TAG_NULL, null, null);
const TRUE_NODE = new JsonNode(TAG_BOOL, true, null);
const FALSE_NODE = new JsonNode(TAG_BOOL, false, null);

const DIGIT_BUF = new Uint8Array(24);

class ByteWriter {
  constructor(initialCap) {
    const cap = Number.isFinite(initialCap) && initialCap > 0 ? Math.floor(initialCap) : 64;
    this.buf = Buffer.allocUnsafe(cap);
    this.len = 0;
  }

  ensure(extra) {
    const need = this.len + extra;
    if (need <= this.buf.length) return;
    let cap = this.buf.length > 0 ? this.buf.length : 64;
    while (cap < need) cap *= 2;
    const next = Buffer.allocUnsafe(cap);
    this.buf.copy(next, 0, 0, this.len);
    this.buf = next;
  }

  writeByte(b) {
    this.ensure(1);
    this.buf[this.len++] = b;
  }

  writeAscii(str) {
    const slen = str.length;
    this.ensure(slen);
    const buf = this.buf;
    let pos = this.len;
    for (let i = 0; i < slen; i++) {
      buf[pos++] = str.charCodeAt(i);
    }
    this.len = pos;
  }

  writeInt(v) {
    if (typeof v === "bigint") {
      this.writeAscii(v.toString());
      return;
    }
    if (v === 0) {
      this.writeByte(48);
      return;
    }
    let n = v;
    if (n < 0) {
      this.writeByte(45);
      n = -n;
    }
    let d = 0;
    while (n > 0) {
      const q = Math.floor(n / 10);
      DIGIT_BUF[d++] = 48 + (n - q * 10);
      n = q;
    }
    this.ensure(d);
    const buf = this.buf;
    let pos = this.len;
    for (let i = d - 1; i >= 0; i--) {
      buf[pos++] = DIGIT_BUF[i];
    }
    this.len = pos;
  }

  writeJsonString(str) {
    const slen = str.length;
    this.ensure(slen + 2);
    this.buf[this.len++] = 34;
    for (let i = 0; i < slen; i++) {
      const ch = str.charCodeAt(i);
      if (ch === 34) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 34;
      } else if (ch === 92) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 92;
      } else if (ch === 8) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 98;
      } else if (ch === 12) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 102;
      } else if (ch === 10) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 110;
      } else if (ch === 13) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 114;
      } else if (ch === 9) {
        this.ensure(2);
        this.buf[this.len++] = 92;
        this.buf[this.len++] = 116;
      } else if (ch < 32) {
        const hex = ch.toString(16).padStart(4, "0");
        this.writeAscii(`\\u${hex}`);
      } else if (ch < 128) {
        this.ensure(1);
        this.buf[this.len++] = ch;
      } else {
        let cp = ch;
        if (ch >= 0xd800 && ch <= 0xdbff && i + 1 < slen) {
          const lo = str.charCodeAt(i + 1);
          if (lo >= 0xdc00 && lo <= 0xdfff) {
            cp = 0x10000 + ((ch - 0xd800) << 10) + (lo - 0xdc00);
            i++;
          }
        }
        if (cp < 0x800) {
          this.ensure(2);
          this.buf[this.len++] = 0xc0 | (cp >> 6);
          this.buf[this.len++] = 0x80 | (cp & 0x3f);
        } else if (cp < 0x10000) {
          this.ensure(3);
          this.buf[this.len++] = 0xe0 | (cp >> 12);
          this.buf[this.len++] = 0x80 | ((cp >> 6) & 0x3f);
          this.buf[this.len++] = 0x80 | (cp & 0x3f);
        } else {
          this.ensure(4);
          this.buf[this.len++] = 0xf0 | (cp >> 18);
          this.buf[this.len++] = 0x80 | ((cp >> 12) & 0x3f);
          this.buf[this.len++] = 0x80 | ((cp >> 6) & 0x3f);
          this.buf[this.len++] = 0x80 | (cp & 0x3f);
        }
      }
    }
    this.writeByte(34);
  }
}

function generateJson(n) {
  const w = new ByteWriter(Math.max(64, n * 128 + 32));
  w.writeAscii('{"items":[');
  for (let i = 0; i < n; i++) {
    if (i > 0) w.writeByte(44);
    w.writeAscii('{"id":');
    w.writeInt(i);
    w.writeAscii(',"active":');
    w.writeAscii((i & 1) === 0 ? "true" : "false");
    w.writeAscii(',"name":"item_');
    w.writeInt(i);
    w.writeAscii('","tags":[');
    w.writeInt(i % 7);
    w.writeByte(44);
    w.writeInt((i + 1) % 7);
    w.writeByte(44);
    w.writeInt((i + 2) % 7);
    w.writeAscii('],"meta":{"score":');
    w.writeInt((i * 37 + 11) % 10000);
    w.writeAscii(',"opt":');
    if (i % 5 === 0) {
      w.writeAscii("null");
    } else {
      w.writeInt((i * 17 + 3) % 1000);
    }
    w.writeAscii("}}");
  }
  w.writeAscii('],"count":');
  w.writeInt(n);
  w.writeByte(125);
  return w.buf.subarray(0, w.len);
}

class Parser {
  constructor(bytes) {
    this.bytes = bytes;
    this.len = bytes.length;
    this.pos = 0;
  }

  skipWs() {
    const b = this.bytes;
    const len = this.len;
    let p = this.pos;
    while (p < len) {
      const c = b[p];
      if (c === 32 || c === 9 || c === 10 || c === 13) p++;
      else break;
    }
    this.pos = p;
  }

  parse() {
    this.skipWs();
    const root = this.parseValue();
    this.skipWs();
    if (this.pos !== this.len) {
      throw new Error(`trailing bytes at ${this.pos}`);
    }
    return root;
  }

  parseValue() {
    this.skipWs();
    if (this.pos >= this.len) {
      throw new Error("unexpected EOF");
    }
    const c = this.bytes[this.pos];
    if (c === 123) return this.parseObject();
    if (c === 91) return this.parseArray();
    if (c === 34) return new JsonNode(TAG_STR, this.parseString(), null);
    if (c === 116) return this.parseTrue();
    if (c === 102) return this.parseFalse();
    if (c === 110) return this.parseNull();
    if (c === 45 || (c >= 48 && c <= 57)) return this.parseInt();
    throw new Error(`unexpected byte ${c} at ${this.pos}`);
  }

  parseTrue() {
    const b = this.bytes;
    const p = this.pos;
    if (p + 4 <= this.len && b[p] === 116 && b[p + 1] === 114 && b[p + 2] === 117 && b[p + 3] === 101) {
      this.pos = p + 4;
      return TRUE_NODE;
    }
    throw new Error(`invalid literal at ${p}`);
  }

  parseFalse() {
    const b = this.bytes;
    const p = this.pos;
    if (
      p + 5 <= this.len &&
      b[p] === 102 &&
      b[p + 1] === 97 &&
      b[p + 2] === 108 &&
      b[p + 3] === 115 &&
      b[p + 4] === 101
    ) {
      this.pos = p + 5;
      return FALSE_NODE;
    }
    throw new Error(`invalid literal at ${p}`);
  }

  parseNull() {
    const b = this.bytes;
    const p = this.pos;
    if (p + 4 <= this.len && b[p] === 110 && b[p + 1] === 117 && b[p + 2] === 108 && b[p + 3] === 108) {
      this.pos = p + 4;
      return NULL_NODE;
    }
    throw new Error(`invalid literal at ${p}`);
  }

  parseInt() {
    const b = this.bytes;
    const len = this.len;
    let p = this.pos;
    let neg = false;
    if (b[p] === 45) {
      neg = true;
      p++;
    }
    if (p >= len || b[p] < 48 || b[p] > 57) {
      throw new Error(`invalid number at ${p}`);
    }
    const start = p;
    let val = 0;
    let digits = 0;
    while (p < len && digits < 15) {
      const d = b[p] - 48;
      if (d < 0 || d > 9) break;
      val = val * 10 + d;
      p++;
      digits++;
    }
    if (p < len && b[p] >= 48 && b[p] <= 57) {
      let big = BigInt(val);
      while (p < len) {
        const d = b[p] - 48;
        if (d < 0 || d > 9) break;
        big = big * 10n + BigInt(d);
        p++;
      }
      this.pos = p;
      return new JsonNode(TAG_INT, neg ? -big : big, null);
    }
    if (p === start) {
      throw new Error(`invalid number at ${p}`);
    }
    this.pos = p;
    return new JsonNode(TAG_INT, neg ? -val : val, null);
  }

  parseString() {
    const b = this.bytes;
    const len = this.len;
    if (b[this.pos] !== 34) {
      throw new Error(`expected '"' at ${this.pos}`);
    }
    const start = this.pos + 1;
    let p = start;
    while (p < len) {
      const c = b[p];
      if (c === 34) {
        this.pos = p + 1;
        return b.toString("utf8", start, p);
      }
      if (c === 92) {
        return this.parseEscapedString(start);
      }
      p++;
    }
    throw new Error("unterminated string");
  }

  parseHex4(p) {
    const b = this.bytes;
    if (p + 4 > this.len) throw new Error("invalid unicode escape");
    let code = 0;
    for (let k = 0; k < 4; k++) {
      const c = b[p + k];
      let d;
      if (c >= 48 && c <= 57) d = c - 48;
      else if (c >= 65 && c <= 70) d = c - 55;
      else if (c >= 97 && c <= 102) d = c - 87;
      else throw new Error("invalid hex digit in unicode escape");
      code = (code << 4) | d;
    }
    return code;
  }

  parseEscapedString(start) {
    const b = this.bytes;
    const len = this.len;
    let p = start;
    let segStart = start;
    let out = "";
    while (p < len) {
      const c = b[p++];
      if (c === 34) {
        if (p - 1 > segStart) out += b.toString("utf8", segStart, p - 1);
        this.pos = p;
        return out;
      }
      if (c === 92) {
        if (p - 1 > segStart) out += b.toString("utf8", segStart, p - 1);
        if (p >= len) throw new Error("unterminated escape");
        const esc = b[p++];
        if (esc === 34) out += '"';
        else if (esc === 92) out += "\\";
        else if (esc === 47) out += "/";
        else if (esc === 98) out += "\b";
        else if (esc === 102) out += "\f";
        else if (esc === 110) out += "\n";
        else if (esc === 114) out += "\r";
        else if (esc === 116) out += "\t";
        else if (esc === 117) {
          const code = this.parseHex4(p);
          p += 4;
          if (code >= 0xd800 && code <= 0xdbff && p + 6 <= len && b[p] === 92 && b[p + 1] === 117) {
            const lo = this.parseHex4(p + 2);
            if (lo >= 0xdc00 && lo <= 0xdfff) {
              out += String.fromCodePoint(0x10000 + ((code - 0xd800) << 10) + (lo - 0xdc00));
              p += 6;
            } else {
              out += String.fromCharCode(code);
            }
          } else {
            out += String.fromCharCode(code);
          }
        } else {
          throw new Error(`invalid escape ${esc}`);
        }
        segStart = p;
      }
    }
    throw new Error("unterminated string");
  }

  parseArray() {
    this.pos++;
    this.skipWs();
    const items = [];
    if (this.pos < this.len && this.bytes[this.pos] === 93) {
      this.pos++;
      return new JsonNode(TAG_ARR, items, null);
    }
    while (true) {
      items.push(this.parseValue());
      this.skipWs();
      if (this.pos >= this.len) throw new Error("unterminated array");
      const c = this.bytes[this.pos];
      if (c === 44) {
        this.pos++;
      } else if (c === 93) {
        this.pos++;
        return new JsonNode(TAG_ARR, items, null);
      } else {
        throw new Error(`expected ',' or ']' at ${this.pos}`);
      }
    }
  }

  parseObject() {
    this.pos++;
    this.skipWs();
    const keys = [];
    const vals = [];
    if (this.pos < this.len && this.bytes[this.pos] === 125) {
      this.pos++;
      return new JsonNode(TAG_OBJ, vals, keys);
    }
    while (true) {
      this.skipWs();
      const k = this.parseString();
      this.skipWs();
      if (this.pos >= this.len || this.bytes[this.pos] !== 58) {
        throw new Error(`expected ':' at ${this.pos}`);
      }
      this.pos++;
      const v = this.parseValue();
      keys.push(k);
      vals.push(v);
      this.skipWs();
      if (this.pos >= this.len) throw new Error("unterminated object");
      const c = this.bytes[this.pos];
      if (c === 44) {
        this.pos++;
      } else if (c === 125) {
        this.pos++;
        return new JsonNode(TAG_OBJ, vals, keys);
      } else {
        throw new Error(`expected ',' or '}' at ${this.pos}`);
      }
    }
  }
}

const U64_MASK = 0xffffffffffffffffn;
let walkNodes = 0;
let walkIntSum = 0n;

function walkAst(node) {
  walkNodes++;
  const tag = node.tag;
  if (tag === TAG_INT) {
    walkIntSum = (walkIntSum + BigInt(node.val)) & U64_MASK;
  } else if (tag === TAG_ARR) {
    const arr = node.val;
    for (let i = 0; i < arr.length; i++) {
      walkAst(arr[i]);
    }
  } else if (tag === TAG_OBJ) {
    const vals = node.val;
    for (let i = 0; i < vals.length; i++) {
      walkAst(vals[i]);
    }
  }
}

function serializeAst(node, w) {
  const tag = node.tag;
  if (tag === TAG_NULL) {
    w.writeAscii("null");
  } else if (tag === TAG_BOOL) {
    w.writeAscii(node.val ? "true" : "false");
  } else if (tag === TAG_INT) {
    w.writeInt(node.val);
  } else if (tag === TAG_STR) {
    w.writeJsonString(node.val);
  } else if (tag === TAG_ARR) {
    const arr = node.val;
    w.writeByte(91);
    for (let i = 0; i < arr.length; i++) {
      if (i > 0) w.writeByte(44);
      serializeAst(arr[i], w);
    }
    w.writeByte(93);
  } else {
    const keys = node.keys;
    const vals = node.val;
    w.writeByte(123);
    for (let i = 0; i < keys.length; i++) {
      if (i > 0) w.writeByte(44);
      w.writeJsonString(keys[i]);
      w.writeByte(58);
      serializeAst(vals[i], w);
    }
    w.writeByte(125);
  }
}

function fnv1a64Hex(buf, len) {
  let hHi = 0xcbf29ce4;
  let hLo = 0x84222325;
  for (let i = 0; i < len; i++) {
    hLo = (hLo ^ buf[i]) >>> 0;
    const p00 = (hLo & 0xffff) * 435;
    const mid = (p00 >>> 16) + (hLo >>> 16) * 435;
    const nextHi = ((mid >>> 16) + Math.imul(hHi, 435) + (hLo << 8)) >>> 0;
    hLo = ((p00 & 0xffff) | (mid << 16)) >>> 0;
    hHi = nextHi;
  }
  return `${hHi.toString(16).padStart(8, "0")}${hLo.toString(16).padStart(8, "0")}`;
}

function solve(n) {
  const raw = generateJson(n);
  const ast = new Parser(raw).parse();

  walkNodes = 0;
  walkIntSum = 0n;
  walkAst(ast);

  const w = new ByteWriter(raw.length);
  serializeAst(ast, w);

  if (w.len !== raw.length) {
    throw new Error(`roundtrip length mismatch: ${w.len} != ${raw.length}`);
  }
  const outBuf = w.buf;
  for (let i = 0; i < raw.length; i++) {
    if (outBuf[i] !== raw[i]) {
      throw new Error(`roundtrip byte mismatch at ${i}`);
    }
  }

  const hex = fnv1a64Hex(outBuf, w.len);
  return `${w.len} ${walkNodes} ${walkIntSum} ${hex}\n`;
}

const rawArg = process.argv[2]?.trim();
const parsed = rawArg ? parseInt(rawArg, 10) : 50;
const n = Number.isInteger(parsed) && parsed >= 0 ? parsed : 50;
const rawIters = process.env.BENCH_ITERS;
const iters = rawIters ? parseInt(rawIters, 10) : 0;
if (Number.isInteger(iters) && iters > 0) {
  let out = "";
  for (let i = 0; i < iters; i++) {
    const t0 = process.hrtime.bigint();
    out = solve(n);
    const dt = process.hrtime.bigint() - t0;
    process.stderr.write(`ITER_NS ${dt}\n`);
  }
  process.stdout.write(out);
} else {
  process.stdout.write(solve(n));
}
