#![forbid(unsafe_code)]

use std::fmt::Write as FmtWrite;
use vstd::prelude::*;

const FNV_OFFSET: u64 = 0xCBF2_9CE4_8422_2325;
const FNV_PRIME: u64 = 1_099_511_628_211;

verus! {

#[inline]
fn fnv_step(h: u64, b: u8) -> u64 {
    (h ^ (b as u64)).wrapping_mul(1_099_511_628_211u64)
}

} // verus!

enum Json {
    Null,
    Bool(bool),
    Int(u64),
    Str(String),
    Arr(Vec<Json>),
    Obj(Vec<(String, Json)>),
}

fn generate_json(n: usize) -> String {
    let mut s = String::with_capacity(n * 112 + 32);
    s.push_str("{\"items\":[");
    for i in 0..n {
        if i > 0 {
            s.push(',');
        }
        let active = if i % 2 == 0 { "true" } else { "false" };
        let score = (i * 37 + 11) % 10000;
        let _ = write!(
            s,
            "{{\"id\":{},\"active\":{},\"name\":\"item_{}\",\"tags\":[{},{},{}],\"meta\":{{\"score\":{},\"opt\":",
            i,
            active,
            i,
            i % 7,
            (i + 1) % 7,
            (i + 2) % 7,
            score
        );
        if i % 5 == 0 {
            s.push_str("null}}");
        } else {
            let opt = (i * 17 + 3) % 1000;
            let _ = write!(s, "{}}}}}", opt);
        }
    }
    let _ = write!(s, "],\"count\":{}}}", n);
    s
}

struct Parser<'a> {
    bytes: &'a [u8],
    pos: usize,
}

impl<'a> Parser<'a> {
    fn new(input: &'a str) -> Self {
        Self {
            bytes: input.as_bytes(),
            pos: 0,
        }
    }

    #[inline]
    fn skip_ws(&mut self) {
        while self.pos < self.bytes.len() {
            match self.bytes[self.pos] {
                b' ' | b'\t' | b'\n' | b'\r' => self.pos += 1,
                _ => break,
            }
        }
    }

    #[inline]
    fn peek(&self) -> Option<u8> {
        self.bytes.get(self.pos).copied()
    }

    fn expect_bytes(&mut self, lit: &[u8]) -> Result<(), &'static str> {
        if self.bytes[self.pos..].starts_with(lit) {
            self.pos += lit.len();
            Ok(())
        } else {
            Err("unexpected literal")
        }
    }

    fn parse_value(&mut self) -> Result<Json, &'static str> {
        self.skip_ws();
        match self.peek() {
            Some(b'n') => {
                self.expect_bytes(b"null")?;
                Ok(Json::Null)
            }
            Some(b't') => {
                self.expect_bytes(b"true")?;
                Ok(Json::Bool(true))
            }
            Some(b'f') => {
                self.expect_bytes(b"false")?;
                Ok(Json::Bool(false))
            }
            Some(b'"') => self.parse_string().map(Json::Str),
            Some(b'[') => self.parse_array(),
            Some(b'{') => self.parse_object(),
            Some(b'0'..=b'9') => self.parse_int(),
            _ => Err("unexpected token"),
        }
    }

    fn parse_int(&mut self) -> Result<Json, &'static str> {
        let start = self.pos;
        let mut val: u64 = 0;
        while self.pos < self.bytes.len() {
            let b = self.bytes[self.pos];
            if b.is_ascii_digit() {
                val = val * 10 + ((b - b'0') as u64);
                self.pos += 1;
            } else {
                break;
            }
        }
        if self.pos == start {
            return Err("expected integer");
        }
        Ok(Json::Int(val))
    }

    fn parse_string(&mut self) -> Result<String, &'static str> {
        if self.peek() != Some(b'"') {
            return Err("expected '\"'");
        }
        self.pos += 1;
        let start = self.pos;
        let mut has_escape = false;
        while self.pos < self.bytes.len() {
            let b = self.bytes[self.pos];
            if b == b'"' {
                let end = self.pos;
                self.pos += 1;
                if !has_escape {
                    let s = std::str::from_utf8(&self.bytes[start..end])
                        .map_err(|_| "invalid utf-8")?;
                    return Ok(s.to_owned());
                }
                return self.unescape(&self.bytes[start..end]);
            }
            if b == b'\\' {
                has_escape = true;
                self.pos += 2;
            } else {
                self.pos += 1;
            }
        }
        Err("unterminated string")
    }

    fn unescape(&self, raw: &[u8]) -> Result<String, &'static str> {
        let mut out = String::with_capacity(raw.len());
        let mut i = 0usize;
        while i < raw.len() {
            let b = raw[i];
            if b == b'\\' {
                i += 1;
                if i >= raw.len() {
                    return Err("trailing backslash");
                }
                match raw[i] {
                    b'"' => out.push('"'),
                    b'\\' => out.push('\\'),
                    b'/' => out.push('/'),
                    b'b' => out.push('\x08'),
                    b'f' => out.push('\x0C'),
                    b'n' => out.push('\n'),
                    b'r' => out.push('\r'),
                    b't' => out.push('\t'),
                    _ => return Err("unsupported escape"),
                }
                i += 1;
            } else {
                out.push(b as char);
                i += 1;
            }
        }
        Ok(out)
    }

    fn parse_array(&mut self) -> Result<Json, &'static str> {
        self.pos += 1;
        self.skip_ws();
        let mut items = Vec::new();
        if self.peek() == Some(b']') {
            self.pos += 1;
            return Ok(Json::Arr(items));
        }
        loop {
            items.push(self.parse_value()?);
            self.skip_ws();
            match self.peek() {
                Some(b',') => {
                    self.pos += 1;
                }
                Some(b']') => {
                    self.pos += 1;
                    return Ok(Json::Arr(items));
                }
                _ => return Err("expected ',' or ']'"),
            }
        }
    }

    fn parse_object(&mut self) -> Result<Json, &'static str> {
        self.pos += 1;
        self.skip_ws();
        let mut fields = Vec::new();
        if self.peek() == Some(b'}') {
            self.pos += 1;
            return Ok(Json::Obj(fields));
        }
        loop {
            self.skip_ws();
            let key = self.parse_string()?;
            self.skip_ws();
            if self.peek() != Some(b':') {
                return Err("expected ':'");
            }
            self.pos += 1;
            let val = self.parse_value()?;
            fields.push((key, val));
            self.skip_ws();
            match self.peek() {
                Some(b',') => {
                    self.pos += 1;
                }
                Some(b'}') => {
                    self.pos += 1;
                    return Ok(Json::Obj(fields));
                }
                _ => return Err("expected ',' or '}'"),
            }
        }
    }

    fn parse_all(&mut self) -> Result<Json, &'static str> {
        let val = self.parse_value()?;
        self.skip_ws();
        if self.pos != self.bytes.len() {
            return Err("trailing characters");
        }
        Ok(val)
    }
}

fn walk(v: &Json) -> (u64, u64) {
    match v {
        Json::Null | Json::Bool(_) | Json::Str(_) => (1, 0),
        Json::Int(n) => (1, *n),
        Json::Arr(items) => {
            let mut cnt = 1u64;
            let mut sum = 0u64;
            for item in items {
                let (c, s) = walk(item);
                cnt += c;
                sum += s;
            }
            (cnt, sum)
        }
        Json::Obj(fields) => {
            let mut cnt = 1u64;
            let mut sum = 0u64;
            for (_, val) in fields {
                let (c, s) = walk(val);
                cnt += c;
                sum += s;
            }
            (cnt, sum)
        }
    }
}

fn write_escaped_str(s: &str, out: &mut String) {
    out.push('"');
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c => out.push(c),
        }
    }
    out.push('"');
}

fn serialize(v: &Json, out: &mut String) {
    match v {
        Json::Null => out.push_str("null"),
        Json::Bool(true) => out.push_str("true"),
        Json::Bool(false) => out.push_str("false"),
        Json::Int(n) => {
            let _ = write!(out, "{}", n);
        }
        Json::Str(s) => write_escaped_str(s, out),
        Json::Arr(items) => {
            out.push('[');
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                serialize(item, out);
            }
            out.push(']');
        }
        Json::Obj(fields) => {
            out.push('{');
            for (i, (k, val)) in fields.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                write_escaped_str(k, out);
                out.push(':');
                serialize(val, out);
            }
            out.push('}');
        }
    }
}

fn fnv1a_64(data: &[u8]) -> u64 {
    let mut h = FNV_OFFSET;
    for &b in data {
        h = fnv_step(h, b);
    }
    let _ = FNV_PRIME;
    h
}

fn main() {
    let n: usize = std::env::args()
        .nth(1)
        .filter(|s| !s.is_empty())
        .and_then(|s| s.parse::<usize>().ok())
        .unwrap_or(50);

    let s = generate_json(n);
    let mut parser = Parser::new(&s);
    let ast = match parser.parse_all() {
        Ok(v) => v,
        Err(e) => {
            eprintln!("parse error: {}", e);
            std::process::exit(1);
        }
    };

    let (node_count, int_sum) = walk(&ast);
    let mut s2 = String::with_capacity(s.len());
    serialize(&ast, &mut s2);

    if s2 != s {
        eprintln!("roundtrip mismatch");
        std::process::exit(1);
    }

    let h = fnv1a_64(s2.as_bytes());
    println!("{} {} {} {:016x}", s2.len(), node_count, int_sum, h);
}
