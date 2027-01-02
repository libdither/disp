//! Fast zero-dependency Stage-0 Disp compiler in Rust (`boot/disp-boot/src/stage0.rs`).
//!
//! Compiles Disp source files (raw + surface syntax, imports, `mutual`, `impl`, `record`, `data`,
//! `match`, `if let`, `export Bundle`, `given`, `test`, `guard`, exact S/K/I bracket abstraction
//! with `COLLECT_MIN = 7` balanced-tuple argument collector) directly into `Arena`.
//!
//! Used exclusively to bootstrap `lib/frontend/cli.disp` (and verify `core/kernel.disp` Merkle
//! lock hashes bit-for-bit in `cargo test`) with ZERO committed binary seeds and ZERO Node/TS.

use crate::arena::{Arena, Node, LEAF_ID};
use rustc_hash::{FxHashMap, FxHashSet};
use std::collections::BTreeMap;
use std::path::{Path, PathBuf};

// ─── 1. Tokenizer ────────────────────────────────────────────────────────────

#[derive(Clone, Debug, PartialEq, Eq)]
enum TokKind {
    Id,
    Num,
    Str,
    Chr,
    Sym,
    Eof,
}

#[derive(Clone, Debug)]
struct Tok {
    kind: TokKind,
    text: String,
    has_nl_before: bool,
    line: usize,
}

const MULTI_SYMS: &[&str] = &[
    ":=>", "...", "<->", "::", ":=", "=>", "->", "<-", "==", "!=", "<=", ">=", "&&", "||", "|>",
    "++", "--",
];

fn tokenize(src: &str) -> Result<Vec<Tok>, String> {
    let chars: Vec<char> = src.chars().collect();
    let n = chars.len();
    let mut i = 0usize;
    let mut line = 1usize;
    let mut toks = Vec::new();
    let mut saw_nl = false;

    while i < n {
        let c = chars[i];
        // Whitespace
        if c.is_whitespace() {
            if c == '\n' {
                line += 1;
                saw_nl = true;
            }
            i += 1;
            continue;
        }
        // Line comment
        if c == '/' && i + 1 < n && chars[i + 1] == '/' {
            i += 2;
            while i < n && chars[i] != '\n' {
                i += 1;
            }
            saw_nl = true;
            continue;
        }
        // Block comment (nested-safe? standard /* ... */)
        if c == '/' && i + 1 < n && chars[i + 1] == '*' {
            i += 2;
            while i + 1 < n && !(chars[i] == '*' && chars[i + 1] == '/') {
                if chars[i] == '\n' {
                    line += 1;
                    saw_nl = true;
                }
                i += 1;
            }
            if i + 1 < n {
                i += 2;
            } else {
                return Err(format!("line {line}: unterminated block comment"));
            }
            continue;
        }
        // String literal `"..."`
        if c == '"' {
            let start_line = line;
            let mut s = String::new();
            i += 1;
            let mut closed = false;
            while i < n {
                let ch = chars[i];
                if ch == '"' {
                    i += 1;
                    closed = true;
                    break;
                }
                // String bodies are verbatim: no escapes, matching the reference lexer.
                if ch == '\n' {
                    line += 1;
                }
                s.push(ch);
                i += 1;
            }
            if !closed {
                return Err(format!("line {start_line}: unterminated string literal"));
            }
            toks.push(Tok { kind: TokKind::Str, text: s, has_nl_before: saw_nl, line: start_line });
            saw_nl = false;
            continue;
        }
        // Char literal `'a'` or `'\n'`
        if c == '\'' {
            let start_line = line;
            i += 1;
            let val: u32 = if i < n && chars[i] == '\\' && i + 1 < n {
                let c2 = chars[i + 1];
                i += 2;
                match c2 {
                    'n' => 10,
                    't' => 9,
                    'r' => 13,
                    '0' => 0,
                    other => other as u32,
                }
            } else if i < n {
                let v = chars[i] as u32;
                i += 1;
                v
            } else {
                return Err(format!("line {start_line}: unterminated char literal"));
            };
            if i >= n || chars[i] != '\'' {
                return Err(format!("line {start_line}: expected closing quote in char literal"));
            }
            i += 1;
            toks.push(Tok {
                kind: TokKind::Chr,
                text: val.to_string(),
                has_nl_before: saw_nl,
                line: start_line,
            });
            saw_nl = false;
            continue;
        }
        // Number literal (decimal or 0x hex)
        if c.is_ascii_digit() {
            let start = i;
            if c == '0' && i + 1 < n && (chars[i + 1] == 'x' || chars[i + 1] == 'X') {
                i += 2;
                while i < n && chars[i].is_ascii_hexdigit() {
                    i += 1;
                }
            } else {
                while i < n && chars[i].is_ascii_digit() {
                    i += 1;
                }
            }
            let s: String = chars[start..i].iter().collect();
            toks.push(Tok { kind: TokKind::Num, text: s, has_nl_before: saw_nl, line });
            saw_nl = false;
            continue;
        }
        // Triangle leaf symbol △
        if c == '△' {
            toks.push(Tok { kind: TokKind::Id, text: "t".into(), has_nl_before: saw_nl, line });
            saw_nl = false;
            i += 1;
            continue;
        }
        // Identifier
        if c.is_ascii_alphabetic() || c == '_' {
            let start = i;
            i += 1;
            while i < n && (chars[i].is_ascii_alphanumeric() || chars[i] == '_' || chars[i] == '\'') {
                i += 1;
            }
            let s: String = chars[start..i].iter().collect();
            toks.push(Tok { kind: TokKind::Id, text: s, has_nl_before: saw_nl, line });
            saw_nl = false;
            continue;
        }
        // Multi-char symbols
        let mut matched = None;
        for &sym in MULTI_SYMS {
            let slen = sym.len();
            if i + slen <= n {
                let ok = sym.chars().enumerate().all(|(k, sc)| chars[i + k] == sc);
                if ok {
                    matched = Some(sym);
                    break;
                }
            }
        }
        if let Some(sym) = matched {
            toks.push(Tok { kind: TokKind::Sym, text: sym.into(), has_nl_before: saw_nl, line });
            saw_nl = false;
            i += sym.len();
            continue;
        }
        // Single-char symbol
        toks.push(Tok { kind: TokKind::Sym, text: c.to_string(), has_nl_before: saw_nl, line });
        saw_nl = false;
        i += 1;
    }

    toks.push(Tok { kind: TokKind::Eof, text: String::new(), has_nl_before: saw_nl, line });
    Ok(toks)
}

// ─── 2. AST (FrontSyntax -> FrontExpr / FrontItem) ───────────────────────────

#[derive(Clone, Debug)]
enum Slot {
    Name(String),
    Tup(Vec<Slot>),
}

#[derive(Clone, Debug)]
enum PatKind {
    LitNum(u64),
    LitStr(String),
    ListNil,
    ListCons(bool), // has_spread
    Ctor { full: String, short: String },
}

#[derive(Clone, Debug)]
struct Pat {
    kind: PatKind,
    binders: Option<Vec<Slot>>,
}

#[derive(Clone, Debug)]
enum SumVarHead {
    Plain(String),
    Named(String, Vec<String>),
    EffOp { name: String, field_names: Vec<String>, ret_ty: Box<Expr> },
}

#[derive(Clone, Debug)]
struct RecTypeField {
    name: String,
    ty: Option<Expr>,
    default: Option<Expr>,
}

#[derive(Clone, Debug)]
enum Expr {
    Leaf,
    Lit(u32),
    Num(u64),
    Str(String),
    TagLit { full: String, short: String },
    Var(String),
    Sugar(String),
    App(Box<Expr>, Box<Expr>),
    Lam(String, Box<Expr>),
    Rec(String, Box<Expr>),
    Let(String, Box<Expr>, Box<Expr>),
    LetPair(String, String, Box<Expr>, Box<Expr>),
    LetTup(Vec<Slot>, Box<Expr>, Box<Expr>),
    IncDec(String, String, Box<Expr>),
    If(Box<Expr>, Box<Expr>, Box<Expr>),
    IfLet(Pat, Box<Expr>, Box<Expr>, Box<Expr>),
    Match(Box<Expr>, Vec<(Pat, Expr)>),
    BinOp(String, Box<Expr>, Box<Expr>),
    Pipe(Box<Expr>, Box<Expr>),
    Field(Box<Expr>, String),
    List(Vec<Expr>),
    ListSpread(Vec<Expr>, Box<Expr>),
    Tuple(Vec<Expr>),
    Record(Vec<(String, Expr)>),
    RecordUpdate(Box<Expr>, Vec<(String, Expr)>),
    RecType(Vec<RecTypeField>),
    SumType(Vec<(SumVarHead, Vec<Expr>)>),
    Use { path: String, is_raw: bool, fills: Option<Vec<(String, Expr)>> },
    Ann(Box<Expr>, Box<Expr>),
    Arrow(Box<Expr>, Box<Expr>),
    Pi { name: String, dom: Box<Expr>, cod: Box<Expr>, is_end: bool },
    ImplicitBinder(Vec<String>, Box<Expr>),
    ArrowDef { is_rec: bool, opt_ty: Option<Box<Expr>>, val: Box<Expr> },
    Try(Box<Expr>),
    TryBind(String, Box<Expr>, Box<Expr>),
    TryIf(Box<Expr>, Box<Expr>, Box<Expr>),
}

#[derive(Clone, Debug)]
enum Item {
    RawBlock(Vec<Item>),
    ItemGroup(Vec<Item>),
    MutualBlock(Vec<Item>),
    ImplBlock(String, Vec<Item>),
    RecordDecl { ctor: String, ty_name: String, fields: Vec<String> },
    DataDecl { name: String, params: Vec<String>, variants: Vec<(String, Vec<(String, Expr)>)> },
    Open(Expr),
    Export(Expr),
    Test(Expr, Expr),
    Given { name: String, opt_ty: Option<Expr>, opt_df: Option<Expr> },
    Let { name: String, opt_ty: Option<Expr>, val: Expr },
    Def { name: String, opt_ty: Option<Expr>, val: Expr },
    GuardDef { guard: Expr, name: String, opt_ty: Option<Expr>, val: Expr },
}

// ─── 3. Recursive-Descent Parser (matching `lib/frontend/parse.disp`) ────────

struct Parser<'a> {
    toks: &'a [Tok],
    pos: usize,
}

impl<'a> Parser<'a> {
    fn new(toks: &'a [Tok]) -> Self {
        Self { toks, pos: 0 }
    }

    fn peek(&self) -> &Tok {
        &self.toks[self.pos.min(self.toks.len() - 1)]
    }

    fn peek_at(&self, off: usize) -> &Tok {
        &self.toks[(self.pos + off).min(self.toks.len() - 1)]
    }

    fn at_eof(&self) -> bool {
        self.peek().kind == TokKind::Eof
    }

    fn is_sym(&self, s: &str) -> bool {
        self.peek().kind == TokKind::Sym && self.peek().text == s
    }

    fn is_sym_at(&self, off: usize, s: &str) -> bool {
        let t = self.peek_at(off);
        t.kind == TokKind::Sym && t.text == s
    }

    fn is_kw(&self, s: &str) -> bool {
        self.peek().kind == TokKind::Id && self.peek().text == s
    }

    fn is_kw_at(&self, off: usize, s: &str) -> bool {
        let t = self.peek_at(off);
        t.kind == TokKind::Id && t.text == s
    }

    fn eat(&mut self) -> Tok {
        let t = self.peek().clone();
        if self.pos + 1 < self.toks.len() {
            self.pos += 1;
        }
        t
    }

    fn maybe_sym(&mut self, s: &str) -> bool {
        if self.is_sym(s) {
            self.eat();
            true
        } else {
            false
        }
    }

    fn maybe_kw(&mut self, s: &str) -> bool {
        if self.is_kw(s) {
            self.eat();
            true
        } else {
            false
        }
    }

    fn expect_sym(&mut self, s: &str) -> Result<(), String> {
        if self.maybe_sym(s) {
            Ok(())
        } else {
            let t = self.peek();
            Err(format!("line {}: expected '{s}', found {:?} ({:?})", t.line, t.text, t.kind))
        }
    }

    fn expect_kw(&mut self, s: &str) -> Result<(), String> {
        if self.maybe_kw(s) {
            Ok(())
        } else {
            let t = self.peek();
            Err(format!("line {}: expected keyword '{s}', found {:?}", t.line, t.text))
        }
    }

    fn expect_ident(&mut self) -> Result<String, String> {
        if self.peek().kind == TokKind::Id {
            Ok(self.eat().text)
        } else {
            let t = self.peek();
            Err(format!("line {}: expected identifier, found {:?}", t.line, t.text))
        }
    }

    fn skip_semi(&mut self) {
        while self.maybe_sym(";") {}
    }

    fn skip_sep(&mut self) {
        while self.maybe_sym(",") || self.maybe_sym(";") {}
    }

    fn read_decl_name(&mut self) -> Result<String, String> {
        let mut s = self.expect_ident()?;
        while self.is_sym(".") && self.peek_at(1).kind == TokKind::Id {
            self.eat();
            s.push('.');
            s.push_str(&self.eat().text);
        }
        Ok(s)
    }

    fn read_pair_names(&mut self) -> Result<Vec<Slot>, String> {
        let mut out = Vec::new();
        loop {
            let slot = if self.maybe_sym("(") {
                Slot::Tup(self.read_pair_names()?)
            } else {
                Slot::Name(self.expect_ident()?)
            };
            out.push(slot);
            if self.maybe_sym(",") {
                continue;
            }
            self.expect_sym(")")?;
            return Ok(out);
        }
    }

    fn parse_num_val(s: &str) -> Result<u64, String> {
        if let Some(hex) = s.strip_prefix("0x").or_else(|| s.strip_prefix("0X")) {
            u64::from_str_radix(hex, 16).map_err(|e| format!("bad hex literal {s}: {e}"))
        } else {
            s.parse::<u64>().map_err(|e| format!("bad nat literal {s}: {e}"))
        }
    }

    fn skip_balanced_from(&self, mut idx: usize) -> usize {
        let mut depth = 0usize;
        while idx < self.toks.len() && self.toks[idx].kind != TokKind::Eof {
            let t = &self.toks[idx];
            if t.kind == TokKind::Sym {
                match t.text.as_str() {
                    "{" | "(" | "[" => depth += 1,
                    "}" | ")" | "]" => {
                        if depth == 0 {
                            return idx + 1;
                        }
                        depth -= 1;
                    }
                    _ => {}
                }
            }
            idx += 1;
        }
        idx
    }

    fn classify_brace(&self) -> &'static str {
        let after_close = self.skip_balanced_from(self.pos);
        if after_close < self.toks.len() && self.toks[after_close].kind == TokKind::Sym {
            if self.toks[after_close].text == "=>" {
                return "lam";
            }
            if self.toks[after_close].text == "->" {
                return "pi";
            }
        }
        if self.is_sym("}") || self.is_sym("...") {
            return "rec";
        }
        let t0 = self.peek();
        if t0.kind == TokKind::Id
            && !matches!(t0.text.as_str(), "let" | "if" | "open")
            && self.is_sym_at(1, ":=")
        {
            return "rec";
        }
        if t0.kind == TokKind::Id && self.is_sym_at(1, ":") {
            return "rectype";
        }
        "block"
    }

    fn is_tup_bind_start(&self) -> bool {
        if !self.is_sym("(") {
            return false;
        }
        let mut probe = Self { toks: self.toks, pos: self.pos + 1 };
        probe.read_pair_names().is_ok() && probe.is_sym("<-")
    }

    fn is_implicit_bracket(&self) -> bool {
        let after_close = self.skip_balanced_from(self.pos + 1);
        after_close < self.toks.len()
            && self.toks[after_close].kind == TokKind::Sym
            && self.toks[after_close].text == "->"
    }

    fn is_incdec_stmt(&self) -> bool {
        if self.peek().kind != TokKind::Id {
            return false;
        }
        if !(self.is_sym_at(1, "++") || self.is_sym_at(1, "--")) {
            return false;
        }
        let after = self.peek_at(2);
        (after.kind == TokKind::Sym && (after.text == ";" || after.text == "}"))
            || (after.kind != TokKind::Eof && after.has_nl_before)
    }

    fn is_postfix_sum_start(&self) -> bool {
        let t = self.peek_at(1);
        if t.kind == TokKind::Sym && t.text == ">" {
            return true;
        }
        if t.kind == TokKind::Id {
            if t.text.as_bytes().first().is_some_and(|b| b.is_ascii_uppercase()) {
                return true;
            }
            if self.is_sym_at(2, ":") {
                return true;
            }
        }
        false
    }

    fn parse_pat(&mut self) -> Result<Pat, String> {
        let t = self.peek().clone();
        if t.kind == TokKind::Num {
            self.eat();
            return Ok(Pat { kind: PatKind::LitNum(Self::parse_num_val(&t.text)?), binders: None });
        }
        if t.kind == TokKind::Chr {
            self.eat();
            return Ok(Pat { kind: PatKind::LitNum(t.text.parse().unwrap_or(0)), binders: None });
        }
        if t.kind == TokKind::Str {
            self.eat();
            return Ok(Pat { kind: PatKind::LitStr(t.text), binders: None });
        }
        if self.maybe_sym("[") {
            if self.maybe_sym("]") {
                return Ok(Pat { kind: PatKind::ListNil, binders: None });
            }
            let mut elems = Vec::new();
            let mut has_spread = false;
            loop {
                if self.maybe_sym("...") {
                    elems.push(Slot::Name(self.expect_ident()?));
                    has_spread = true;
                    self.expect_sym("]")?;
                    break;
                }
                elems.push(Slot::Name(self.expect_ident()?));
                if self.maybe_sym(",") {
                    continue;
                }
                self.expect_sym("]")?;
                break;
            }
            return Ok(Pat { kind: PatKind::ListCons(has_spread), binders: Some(elems) });
        }
        let full = self.read_decl_name()?;
        let short = full.rsplit('.').next().unwrap_or(&full).to_string();
        let binders = if self.maybe_sym("(") {
            if self.maybe_sym(")") {
                Some(Vec::new())
            } else {
                Some(self.read_pair_names()?)
            }
        } else {
            None
        };
        Ok(Pat { kind: PatKind::Ctor { full, short }, binders })
    }

    fn parse_params(&mut self) -> Result<Vec<(String, Option<Expr>)>, String> {
        let mut ps = Vec::new();
        while !self.is_sym("}") && !self.at_eof() {
            let nm = self.expect_ident()?;
            let ty = if self.maybe_sym(":") { Some(self.parse_expr()?) } else { None };
            ps.push((nm, ty));
            if !self.maybe_sym(",") {
                self.maybe_sym(";");
            }
        }
        self.expect_sym("}")?;
        Ok(ps)
    }

    fn parse_rectype_fields(&mut self) -> Result<Vec<RecTypeField>, String> {
        let mut fs = Vec::new();
        while !self.is_sym("}") && !self.at_eof() {
            let nm = self.expect_ident()?;
            let ty = if self.maybe_sym(":") { Some(self.parse_expr()?) } else { None };
            let default = if self.maybe_sym(":=") { Some(self.parse_expr()?) } else { None };
            fs.push(RecTypeField { name: nm, ty, default });
            self.skip_sep();
        }
        self.expect_sym("}")?;
        Ok(fs)
    }

    fn parse_rec_fields(&mut self) -> Result<Vec<(String, Expr)>, String> {
        let mut fs = Vec::new();
        while !self.is_sym("}") && !self.at_eof() {
            let nm = self.expect_ident()?;
            self.expect_sym(":=")?;
            let v = self.parse_expr()?;
            fs.push((nm, v));
            self.skip_sep();
        }
        self.expect_sym("}")?;
        Ok(fs)
    }

    fn parse_sum_type_expr(&mut self) -> Result<Expr, String> {
        let a = self.parse_add()?;
        if self.maybe_sym("->") {
            let b = self.parse_sum_type_expr()?;
            Ok(Expr::Arrow(Box::new(a), Box::new(b)))
        } else {
            Ok(a)
        }
    }

    fn parse_sum_variants(&mut self) -> Result<Vec<(SumVarHead, Vec<Expr>)>, String> {
        let mut vs = Vec::new();
        while !self.is_sym(">") && !self.at_eof() {
            let vnm = self.expect_ident()?;
            if !self.maybe_sym(":") {
                vs.push((SumVarHead::Plain(vnm), Vec::new()));
            } else if self.maybe_sym("[") {
                let mut args = Vec::new();
                if !self.maybe_sym("]") {
                    loop {
                        args.push(self.parse_expr()?);
                        if !self.maybe_sym(",") {
                            break;
                        }
                    }
                    self.expect_sym("]")?;
                }
                vs.push((SumVarHead::Plain(vnm), args));
            } else if self.maybe_sym("{") {
                let ps = self.parse_params()?;
                let fnms: Vec<String> = ps.iter().map(|(n, _)| n.clone()).collect();
                let ftys: Vec<Expr> = ps
                    .into_iter()
                    .map(|(_, t)| t.unwrap_or_else(|| Expr::Var("Tree".into())))
                    .collect();
                if self.maybe_sym("->") {
                    let ret = self.parse_sum_type_expr()?;
                    vs.push((
                        SumVarHead::EffOp { name: vnm, field_names: fnms, ret_ty: Box::new(ret) },
                        ftys,
                    ));
                } else {
                    vs.push((SumVarHead::Named(vnm, fnms), ftys));
                }
            } else {
                let ty = self.parse_sum_type_expr()?;
                vs.push((SumVarHead::Plain(vnm), vec![ty]));
            }
            self.skip_sep();
        }
        self.expect_sym(">")?;
        Ok(vs)
    }

    fn parse_expr(&mut self) -> Result<Expr, String> {
        let a = self.parse_path()?;
        if self.maybe_sym("->") {
            let b = self.parse_expr()?;
            Ok(Expr::Arrow(Box::new(a), Box::new(b)))
        } else {
            Ok(a)
        }
    }

    fn parse_test_lhs(&mut self) -> Result<Expr, String> {
        let a = self.parse_path_no_eq()?;
        if self.maybe_sym("->") {
            let b = self.parse_test_lhs()?;
            Ok(Expr::Arrow(Box::new(a), Box::new(b)))
        } else {
            Ok(a)
        }
    }

    fn parse_path_no_eq(&mut self) -> Result<Expr, String> {
        let lhs = self.parse_or()?;
        if self.maybe_sym("<->") {
            let carrier = if self.maybe_sym("[") {
                let ty = self.parse_expr()?;
                self.expect_sym("]")?;
                Some(ty)
            } else {
                None
            };
            let rhs = self.parse_or()?;
            if self.is_sym("<->") {
                return Err("non-associative path operator".into());
            }
            if let Some(ty) = carrier {
                Ok(Expr::App(
                    Box::new(Expr::App(
                        Box::new(Expr::App(Box::new(Expr::Sugar("Path".into())), Box::new(ty))),
                        Box::new(lhs),
                    )),
                    Box::new(rhs),
                ))
            } else {
                Ok(Expr::BinOp("<->".into(), Box::new(lhs), Box::new(rhs)))
            }
        } else {
            Ok(lhs)
        }
    }

    fn parse_path(&mut self) -> Result<Expr, String> {
        let lhs = self.parse_or()?;
        if self.maybe_sym("<->") {
            let carrier = if self.maybe_sym("[") {
                let ty = self.parse_expr()?;
                self.expect_sym("]")?;
                Some(ty)
            } else {
                None
            };
            let rhs = self.parse_or()?;
            if self.is_sym("<->") || self.is_sym("=") {
                return Err("non-associative path operator".into());
            }
            if let Some(ty) = carrier {
                Ok(Expr::App(
                    Box::new(Expr::App(
                        Box::new(Expr::App(Box::new(Expr::Sugar("Path".into())), Box::new(ty))),
                        Box::new(lhs),
                    )),
                    Box::new(rhs),
                ))
            } else {
                Ok(Expr::BinOp("<->".into(), Box::new(lhs), Box::new(rhs)))
            }
        } else if self.maybe_sym("=") {
            let rhs = self.parse_or()?;
            if self.is_sym("=") || self.is_sym("<->") {
                return Err("non-associative equality operator".into());
            }
            Ok(Expr::BinOp("=".into(), Box::new(lhs), Box::new(rhs)))
        } else {
            Ok(lhs)
        }
    }

    fn parse_or(&mut self) -> Result<Expr, String> {
        let a = self.parse_and()?;
        if self.maybe_sym("||") {
            let b = self.parse_or()?;
            Ok(Expr::BinOp("||".into(), Box::new(a), Box::new(b)))
        } else {
            Ok(a)
        }
    }

    fn parse_and(&mut self) -> Result<Expr, String> {
        let a = self.parse_cmp()?;
        if self.maybe_sym("&&") {
            let b = self.parse_and()?;
            Ok(Expr::BinOp("&&".into(), Box::new(a), Box::new(b)))
        } else {
            Ok(a)
        }
    }

    fn parse_cmp(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_add()?;
        loop {
            let op = if self.peek().kind == TokKind::Sym
                && matches!(self.peek().text.as_str(), "==" | "!=" | "<" | ">" | "<=" | ">=")
            {
                self.eat().text
            } else {
                break;
            };
            let rhs = self.parse_add()?;
            lhs = Expr::BinOp(op, Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }

    fn parse_add(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_mul()?;
        loop {
            let op = if self.peek().kind == TokKind::Sym
                && matches!(self.peek().text.as_str(), "+" | "-" | "++")
            {
                self.eat().text
            } else {
                break;
            };
            let rhs = self.parse_mul()?;
            lhs = Expr::BinOp(op, Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }

    fn parse_mul(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_pipe()?;
        while self.maybe_sym("*") {
            let rhs = self.parse_pipe()?;
            lhs = Expr::BinOp("*".into(), Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }

    fn parse_pipe(&mut self) -> Result<Expr, String> {
        let mut lhs = self.parse_unary()?;
        while self.maybe_sym("|>") {
            let rhs = self.parse_unary()?;
            lhs = Expr::Pipe(Box::new(lhs), Box::new(rhs));
        }
        Ok(lhs)
    }

    fn parse_unary(&mut self) -> Result<Expr, String> {
        if self.maybe_sym("!") {
            let e = self.parse_unary()?;
            Ok(Expr::App(Box::new(Expr::Sugar("not".into())), Box::new(e)))
        } else {
            self.parse_postfix()
        }
    }

    fn parse_postfix(&mut self) -> Result<Expr, String> {
        let mut e = self.parse_atom()?;
        loop {
            if self.is_sym("(") && !self.peek().has_nl_before && !self.is_tup_bind_start() {
                self.eat();
                if self.maybe_sym(")") {
                    e = Expr::App(Box::new(e), Box::new(Expr::Leaf));
                } else {
                    loop {
                        let a = self.parse_expr()?;
                        e = Expr::App(Box::new(e), Box::new(a));
                        if !self.maybe_sym(",") {
                            break;
                        }
                    }
                    self.expect_sym(")")?;
                }
            } else if self.is_sym("?") && !self.peek().has_nl_before {
                self.eat();
                e = Expr::Try(Box::new(e));
            } else if self.is_sym(".") && self.peek_at(1).kind == TokKind::Id {
                self.eat();
                let fld = self.eat().text;
                e = Expr::Field(Box::new(e), fld);
            } else if self.is_sym("{") && !self.peek().has_nl_before {
                let saved = self.pos;
                self.eat();
                let bk = self.classify_brace();
                if bk == "rec" || bk == "rectype" {
                    let arg = self.parse_brace_expr()?;
                    e = Expr::App(Box::new(e), Box::new(arg));
                } else {
                    self.pos = saved;
                    break;
                }
            } else if self.is_sym("<") && !self.peek().has_nl_before && self.is_postfix_sum_start() {
                let saved = self.pos;
                self.eat();
                if let Ok(vs) = self.parse_sum_variants() {
                    e = Expr::App(Box::new(e), Box::new(Expr::SumType(vs)));
                } else {
                    self.pos = saved;
                    break;
                }
            } else {
                break;
            }
        }
        Ok(e)
    }

    fn parse_brace_expr(&mut self) -> Result<Expr, String> {
        match self.classify_brace() {
            "lam" => {
                let ps = self.parse_params()?;
                self.expect_sym("=>")?;
                let body = self.parse_expr()?;
                let nms: Vec<String> = ps.into_iter().map(|(n, _)| n).collect();
                Ok(wrap_lams(&nms, body))
            }
            "pi" => {
                let ps = self.parse_params()?;
                self.expect_sym("->")?;
                let cod = self.parse_expr()?;
                Ok(wrap_pis(&ps, cod))
            }
            "rec" => {
                if self.maybe_sym("...") {
                    let base = self.parse_expr()?;
                    self.skip_sep();
                    let fs = self.parse_rec_fields()?;
                    Ok(Expr::RecordUpdate(Box::new(base), fs))
                } else {
                    Ok(Expr::Record(self.parse_rec_fields()?))
                }
            }
            "rectype" => Ok(Expr::RecType(self.parse_rectype_fields()?)),
            _ => self.parse_block(),
        }
    }

    fn parse_block(&mut self) -> Result<Expr, String> {
        if self.maybe_kw("let") {
            let is_rec = self.maybe_kw("rec");
            if self.maybe_sym("(") {
                let nms = self.read_pair_names()?;
                self.expect_sym(":=")?;
                let v = self.parse_expr()?;
                self.skip_semi();
                let b = self.parse_block()?;
                return Ok(Expr::LetTup(nms, Box::new(v), Box::new(b)));
            }
            let nm = self.expect_ident()?;
            let (_, v) = self.parse_binding_rhs(&nm, is_rec)?;
            self.skip_semi();
            let b = self.parse_block()?;
            return Ok(Expr::Let(nm, Box::new(v), Box::new(b)));
        }
        if self.is_incdec_stmt() {
            let nm = self.eat().text;
            let op = self.eat().text;
            self.skip_semi();
            let b = self.parse_block()?;
            return Ok(Expr::IncDec(nm, op, Box::new(b)));
        }
        if self.peek().kind == TokKind::Id && self.is_sym_at(1, "<-") {
            let nm = self.eat().text;
            self.eat();
            let rhs = self.parse_expr()?;
            self.skip_semi();
            let b = self.parse_block()?;
            return Ok(Expr::App(
                Box::new(Expr::App(Box::new(Expr::Sugar("eff_bind".into())), Box::new(rhs))),
                Box::new(Expr::Lam(nm, Box::new(b))),
            ));
        }
        if self.is_tup_bind_start() {
            self.eat(); // (
            let nms = self.read_pair_names()?;
            self.expect_sym("<-")?;
            let rhs = self.parse_expr()?;
            self.skip_semi();
            let b = self.parse_block()?;
            let body = wrap_let_pair_slots(&nms, Expr::Var("__bind_tmp".into()), b);
            return Ok(Expr::App(
                Box::new(Expr::App(Box::new(Expr::Sugar("eff_bind".into())), Box::new(rhs))),
                Box::new(Expr::Lam("__bind_tmp".into(), Box::new(body))),
            ));
        }
        let e1 = self.parse_expr()?;
        self.skip_semi();
        if self.maybe_sym("}") {
            Ok(e1)
        } else {
            let b = self.parse_block()?;
            Ok(Expr::App(
                Box::new(Expr::App(Box::new(Expr::Sugar("eff_bind".into())), Box::new(e1))),
                Box::new(Expr::Lam("_".into(), Box::new(b))),
            ))
        }
    }

    fn parse_atom(&mut self) -> Result<Expr, String> {
        if self.at_eof() {
            return Err(format!("line {}: unexpected EOF in expression", self.peek().line));
        }
        let t = self.peek().clone();
        match t.kind {
            TokKind::Num => {
                self.eat();
                Ok(Expr::Num(Self::parse_num_val(&t.text)?))
            }
            TokKind::Chr => {
                self.eat();
                Ok(Expr::Num(t.text.parse().unwrap_or(0)))
            }
            TokKind::Str => {
                self.eat();
                Ok(Expr::Str(t.text))
            }
            TokKind::Id => match t.text.as_str() {
                "if" if self.is_kw_at(1, "let") => {
                    self.eat();
                    self.eat();
                    let pat = self.parse_pat()?;
                    self.expect_sym("=")?;
                    let scrut = self.parse_expr()?;
                    self.expect_sym("{")?;
                    let th = self.parse_block()?;
                    self.expect_kw("else")?;
                    let el = if self.is_kw("if") {
                        self.parse_atom()?
                    } else {
                        self.expect_sym("{")?;
                        self.parse_block()?
                    };
                    Ok(Expr::IfLet(pat, Box::new(scrut), Box::new(th), Box::new(el)))
                }
                "if" => {
                    self.eat();
                    let has_lp = self.maybe_sym("(");
                    let cond = self.parse_expr()?;
                    if has_lp {
                        self.expect_sym(")")?;
                    }
                    self.expect_sym("{")?;
                    let th = self.parse_block()?;
                    self.expect_kw("else")?;
                    let el = if self.is_kw("if") {
                        self.parse_atom()?
                    } else {
                        self.expect_sym("{")?;
                        self.parse_block()?
                    };
                    Ok(Expr::If(Box::new(cond), Box::new(th), Box::new(el)))
                }
                "match" => {
                    self.eat();
                    let scrut = self.parse_expr()?;
                    self.expect_sym("{")?;
                    let mut arms = Vec::new();
                    while !self.is_sym("}") && !self.at_eof() {
                        let pat = self.parse_pat()?;
                        self.expect_sym("=>")?;
                        let body = self.parse_expr()?;
                        arms.push((pat, body));
                        self.skip_sep();
                    }
                    self.expect_sym("}")?;
                    Ok(Expr::Match(Box::new(scrut), arms))
                }
                "use" => {
                    self.eat();
                    let is_raw = self.maybe_kw("raw");
                    let pt = self.peek().clone();
                    if pt.kind != TokKind::Str {
                        return Err(format!("line {}: expected string path after 'use'", pt.line));
                    }
                    self.eat();
                    let fills = if self.maybe_sym("{") {
                        Some(self.parse_rec_fields()?)
                    } else {
                        None
                    };
                    Ok(Expr::Use { path: pt.text, is_raw, fills })
                }
                "t" => {
                    self.eat();
                    Ok(Expr::Leaf)
                }
                _ => {
                    self.eat();
                    Ok(Expr::Var(t.text))
                }
            },
            TokKind::Sym => match t.text.as_str() {
                "(" => {
                    self.eat();
                    let e1 = self.parse_expr()?;
                    if self.maybe_sym(":") {
                        let ty = self.parse_expr()?;
                        self.expect_sym(")")?;
                        Ok(Expr::Ann(Box::new(e1), Box::new(ty)))
                    } else if self.maybe_sym(",") {
                        let mut es = vec![e1];
                        loop {
                            es.push(self.parse_expr()?);
                            if !self.maybe_sym(",") {
                                break;
                            }
                        }
                        self.expect_sym(")")?;
                        Ok(Expr::Tuple(es))
                    } else {
                        self.expect_sym(")")?;
                        Ok(e1)
                    }
                }
                "[" => {
                    if self.is_implicit_bracket() {
                        self.eat();
                        let mut ps = Vec::new();
                        loop {
                            let pnm = self.expect_ident()?;
                            if self.maybe_sym(":") {
                                let _ = self.parse_expr()?;
                            }
                            ps.push(pnm);
                            if self.maybe_sym(",") {
                                continue;
                            }
                            self.expect_sym("]")?;
                            break;
                        }
                        self.expect_sym("->")?;
                        let body = self.parse_expr()?;
                        Ok(Expr::ImplicitBinder(ps, Box::new(body)))
                    } else {
                        self.eat();
                        if self.maybe_sym("]") {
                            return Ok(Expr::List(Vec::new()));
                        }
                        let mut elems = Vec::new();
                        loop {
                            if self.maybe_sym("...") {
                                let tl = self.parse_expr()?;
                                self.expect_sym("]")?;
                                return Ok(Expr::ListSpread(elems, Box::new(tl)));
                            }
                            elems.push(self.parse_expr()?);
                            if self.maybe_sym(",") {
                                continue;
                            }
                            self.expect_sym("]")?;
                            return Ok(Expr::List(elems));
                        }
                    }
                }
                "{" => {
                    self.eat();
                    self.parse_brace_expr()
                }
                "<" => {
                    self.eat();
                    Ok(Expr::SumType(self.parse_sum_variants()?))
                }
                _ => Err(format!("line {}: unexpected token {:?} in expression", t.line, t.text)),
            },
            TokKind::Eof => Err(format!("line {}: unexpected EOF", t.line)),
        }
    }

    fn has_leading_named_binder(mut ty: &Expr) -> bool {
        loop {
            match ty {
                Expr::Pi { .. } => return true,
                Expr::ImplicitBinder(_, body) => ty = body,
                Expr::App(f, a) => {
                    if let (Expr::Var(fnm) | Expr::Sugar(fnm), Expr::Lam(_, body)) =
                        (f.as_ref(), a.as_ref())
                    {
                        if fnm == "Implicit" {
                            ty = body;
                            continue;
                        }
                    }
                    return false;
                }
                _ => return false,
            }
        }
    }

    fn parse_binding_rhs(&mut self, nm: &str, is_rec: bool) -> Result<(Option<Expr>, Expr), String> {
        let is_doc = self.maybe_sym("::");
        let is_chk = if is_doc { false } else { self.maybe_sym(":") };
        let opt_ty = if is_doc || is_chk { Some(self.parse_expr()?) } else { None };
        let is_arrow = self.maybe_sym(":=>");
        if is_arrow {
            match opt_ty.as_ref() {
                None => {
                    return Err(
                        "parse: ':=>' requires a ':' or '::' annotation to bind parameters from"
                            .into(),
                    );
                }
                Some(ty) if !Self::has_leading_named_binder(ty) => {
                    return Err(
                        "parse: ':=>' needs leading named binder parameters ({x : A} -> ...) to bind from"
                            .into(),
                    );
                }
                Some(_) => {}
            }
        } else {
            self.expect_sym(":=")?;
        }
        let raw_val = self.parse_expr()?;
        let chk_ty = if is_chk { opt_ty.clone() } else { None };
        let val = if is_arrow {
            Expr::ArrowDef { is_rec, opt_ty: opt_ty.map(Box::new), val: Box::new(raw_val) }
        } else if is_rec {
            Expr::Rec(nm.to_string(), Box::new(raw_val))
        } else {
            raw_val
        };
        Ok((chk_ty, val))
    }

    fn is_raw_decl_next(&self) -> bool {
        let t = self.peek_at(1);
        t.kind != TokKind::Eof
            && !(t.kind == TokKind::Sym
                && matches!(
                    t.text.as_str(),
                    ":" | "::" | ":=" | ":=>" | "=" | "(" | "." | "," | ";" | "}"
                ))
    }

    fn is_test_decl_next(&self) -> bool {
        let t = self.peek_at(1);
        !(t.kind == TokKind::Sym && matches!(t.text.as_str(), ":" | "::" | ":=" | ":=>"))
    }

    fn parse_item(&mut self) -> Result<Item, String> {
        if self.is_kw("raw") && self.is_sym_at(1, "{") {
            self.eat();
            self.eat();
            let its = self.parse_items()?;
            self.expect_sym("}")?;
            return Ok(Item::RawBlock(its));
        }
        if self.is_kw("raw") && self.is_raw_decl_next() {
            self.eat();
            let it = self.parse_item()?;
            return Ok(Item::RawBlock(vec![it]));
        }
        if self.is_kw("mutual") && self.is_sym_at(1, "{") {
            self.eat();
            self.eat();
            let its = self.parse_items()?;
            self.expect_sym("}")?;
            return Ok(Item::MutualBlock(its));
        }
        if self.is_kw("open") && self.is_kw_at(1, "given") && self.is_sym_at(2, "{") {
            self.eat();
            self.eat();
            self.eat();
            let gs = self.parse_given_entries()?;
            return Ok(Item::ItemGroup(gs));
        }
        if self.is_kw("open") && self.is_kw_at(1, "given") && self.peek_at(2).kind == TokKind::Id {
            self.eat();
            let gnm = self.peek_at(1).text.clone();
            let g_it = self.parse_item()?;
            return Ok(Item::ItemGroup(vec![g_it, Item::Open(Expr::Var(gnm))]));
        }
        if self.maybe_kw("open") {
            return Ok(Item::Open(self.parse_expr()?));
        }
        if self.maybe_kw("export") {
            return Ok(Item::Export(self.parse_expr()?));
        }
        if self.is_kw("test") && self.is_test_decl_next() {
            self.eat();
            let lhs = self.parse_test_lhs()?;
            self.expect_sym("=")?;
            let rhs = self.parse_expr()?;
            return Ok(Item::Test(lhs, rhs));
        }
        if self.is_kw("given") && self.is_sym_at(1, "{") {
            self.eat();
            self.eat();
            return Ok(Item::ItemGroup(self.parse_given_entries()?));
        }
        if self.is_kw("given") && self.peek_at(1).kind == TokKind::Id {
            self.eat();
            let nm = self.expect_ident()?;
            let opt_ty = if self.maybe_sym(":") { Some(self.parse_expr()?) } else { None };
            let opt_df = if self.maybe_sym(":=") { Some(self.parse_expr()?) } else { None };
            return Ok(Item::Given { name: nm, opt_ty, opt_df });
        }
        if self.is_kw("data") && self.peek_at(1).kind == TokKind::Id {
            self.eat();
            let dnm = self.expect_ident()?;
            let mut params = Vec::new();
            if self.maybe_sym("(") {
                loop {
                    let p = self.expect_ident()?;
                    if self.maybe_sym(":") {
                        let _ = self.parse_expr()?;
                    }
                    params.push(p);
                    if self.maybe_sym(",") {
                        continue;
                    }
                    self.expect_sym(")")?;
                    break;
                }
            }
            self.expect_sym(":=")?;
            self.maybe_sym("|");
            let mut variants = Vec::new();
            loop {
                let cnm = self.expect_ident()?;
                let mut fields = Vec::new();
                if self.is_sym("(") && !self.peek().has_nl_before {
                    self.eat();
                    let mut idx = 0usize;
                    if !self.maybe_sym(")") {
                        loop {
                            let (fnm, fty) = if self.peek().kind == TokKind::Id && self.is_sym_at(1, ":") {
                                let n = self.eat().text;
                                self.eat();
                                (n, self.parse_expr()?)
                            } else {
                                (format!("_f{idx}"), self.parse_expr()?)
                            };
                            idx += 1;
                            fields.push((fnm, fty));
                            if !self.maybe_sym(",") {
                                break;
                            }
                        }
                        self.expect_sym(")")?;
                    }
                }
                variants.push((cnm, fields));
                if !self.maybe_sym("|") {
                    break;
                }
            }
            return Ok(Item::DataDecl { name: dnm, params, variants });
        }
        if self.is_kw("record") && self.peek_at(1).kind == TokKind::Id {
            self.eat();
            let ctor = self.read_decl_name()?;
            let _ = self.maybe_sym("::") || self.maybe_sym(":");
            self.expect_sym("{")?;
            let ps = self.parse_params()?;
            self.expect_sym("->")?;
            let ty_e = self.parse_expr()?;
            let ty_name = match ty_e {
                Expr::Var(s) => s,
                _ => ctor.clone(),
            };
            let fields = ps.into_iter().map(|(n, _)| n).collect();
            return Ok(Item::RecordDecl { ctor, ty_name, fields });
        }
        if self.is_kw("impl") && self.peek_at(1).kind == TokKind::Id {
            self.eat();
            let ns = self.read_decl_name()?;
            self.expect_sym("{")?;
            let its = self.parse_items()?;
            self.expect_sym("}")?;
            return Ok(Item::ImplBlock(ns, its));
        }
        if self.is_kw("guard") && self.is_sym_at(1, "(") {
            self.eat();
            self.eat();
            let g = self.parse_expr()?;
            self.expect_sym(")")?;
            let is_rec = self.maybe_kw("rec");
            let nm = self.read_decl_name()?;
            let (opt_ty, val) = self.parse_binding_rhs(&nm, is_rec)?;
            return Ok(Item::GuardDef { guard: g, name: nm, opt_ty, val });
        }
        if self.is_kw("let") && (self.is_kw_at(1, "rec") || self.peek_at(1).kind == TokKind::Id) {
            self.eat();
            let is_rec = self.maybe_kw("rec");
            let nm = self.read_decl_name()?;
            let (opt_ty, val) = self.parse_binding_rhs(&nm, is_rec)?;
            return Ok(Item::Let { name: nm, opt_ty, val });
        }
        let is_rec = self.maybe_kw("rec");
        let nm = self.read_decl_name()?;
        let (opt_ty, val) = self.parse_binding_rhs(&nm, is_rec)?;
        Ok(Item::Def { name: nm, opt_ty, val })
    }

    fn parse_given_entries(&mut self) -> Result<Vec<Item>, String> {
        let mut gs = Vec::new();
        while !self.is_sym("}") && !self.at_eof() {
            let nm = self.expect_ident()?;
            let opt_ty = if self.maybe_sym(":") { Some(self.parse_expr()?) } else { None };
            let opt_df = if self.maybe_sym(":=") { Some(self.parse_expr()?) } else { None };
            gs.push(Item::Given { name: nm, opt_ty, opt_df });
            self.skip_sep();
        }
        self.expect_sym("}")?;
        Ok(gs)
    }

    fn parse_items(&mut self) -> Result<Vec<Item>, String> {
        let mut out = Vec::new();
        self.skip_semi();
        while !self.at_eof() && !self.is_sym("}") {
            out.push(self.parse_item()?);
            self.skip_semi();
        }
        Ok(out)
    }
}

// ─── 4. Desugaring (exact mirror of `desugar.disp` + `desugar_mutual.disp`) ─

fn wrap_lams(params: &[String], mut body: Expr) -> Expr {
    for p in params.iter().rev() {
        body = Expr::Lam(p.clone(), Box::new(body));
    }
    body
}

fn wrap_apps(mut f: Expr, args: Vec<Expr>) -> Expr {
    for a in args {
        f = Expr::App(Box::new(f), Box::new(a));
    }
    f
}

fn wrap_pis(ps: &[(String, Option<Expr>)], cod: Expr) -> Expr {
    if ps.is_empty() {
        return cod;
    }
    let mut cur = cod;
    for (i, (nm, opt_ty)) in ps.iter().enumerate().rev() {
        let dom = opt_ty.clone().unwrap_or_else(|| Expr::Var("Tree".into()));
        cur = Expr::Pi {
            name: nm.clone(),
            dom: Box::new(dom),
            cod: Box::new(cur),
            is_end: i + 1 == ps.len(),
        };
    }
    cur
}

fn emit_pair_bindings(slots: &[Slot], src: Expr, out: &mut Vec<(String, Expr)>, prefix: &str) {
    for (k, sub) in slots.iter().enumerate() {
        if matches!(sub, Slot::Name(s) if s == "_") {
            continue;
        }
        let mut cur = src.clone();
        for _ in 0..k {
            cur = Expr::Field(Box::new(cur), "snd".into());
        }
        if k + 1 < slots.len() {
            cur = Expr::Field(Box::new(cur), "fst".into());
        }
        match sub {
            Slot::Name(s) => out.push((s.clone(), cur)),
            Slot::Tup(inner) => {
                let tmp = format!("{prefix}_{k}");
                out.push((tmp.clone(), cur));
                emit_pair_bindings(inner, Expr::Var(tmp.clone()), out, &tmp);
            }
        }
    }
}

fn wrap_let_pair_slots(nms: &[Slot], cur_e: Expr, body_e: Expr) -> Expr {
    let mut lets = Vec::new();
    emit_pair_bindings(nms, cur_e, &mut lets, "__pb");
    let mut result = body_e;
    for (nm, val) in lets.into_iter().rev() {
        result = Expr::Let(nm, Box::new(val), Box::new(result));
    }
    result
}

fn wrap_let_pairs(nms: &[Slot], v_e: Expr, body_e: Expr) -> Expr {
    if nms.is_empty() {
        return body_e;
    }
    if nms.len() == 1 {
        return match &nms[0] {
            Slot::Tup(sub) => Expr::Let(
                "__pair_tmp".into(),
                Box::new(v_e),
                Box::new(wrap_let_pair_slots(sub, Expr::Var("__pair_tmp".into()), body_e)),
            ),
            Slot::Name(s) if s == "_" => body_e,
            Slot::Name(s) => Expr::Let(s.clone(), Box::new(v_e), Box::new(body_e)),
        };
    }
    if nms.len() == 2 {
        if let (Slot::Name(a), Slot::Name(b)) = (&nms[0], &nms[1]) {
            return Expr::LetPair(a.clone(), b.clone(), Box::new(v_e), Box::new(body_e));
        }
    }
    Expr::Let(
        "__pair_tmp".into(),
        Box::new(v_e),
        Box::new(wrap_let_pair_slots(nms, Expr::Var("__pair_tmp".into()), body_e)),
    )
}

fn peel_pi_groups(mut ty: &Expr) -> Vec<Vec<String>> {
    let mut groups = Vec::new();
    let mut cur = Vec::new();
    loop {
        match ty {
            Expr::Pi { name, cod, is_end, .. } => {
                cur.push(name.clone());
                if *is_end {
                    groups.push(std::mem::take(&mut cur));
                }
                ty = cod;
            }
            Expr::App(f, a) => {
                if let (Expr::Var(fnm), Expr::Lam(_, body)) = (f.as_ref(), a.as_ref()) {
                    if fnm == "Implicit" {
                        ty = body;
                        continue;
                    }
                }
                break;
            }
            _ => break,
        }
    }
    if !cur.is_empty() {
        groups.push(cur);
    }
    groups
}

fn lower_arrow_def(nm: &str, is_rec: bool, opt_ty: Option<&Expr>, val_d: Expr) -> Expr {
    if let Some(ty) = opt_ty {
        let gs = peel_pi_groups(ty);
        if is_rec {
            if gs.is_empty() {
                Expr::Rec(nm.into(), Box::new(val_d))
            } else {
                let last_g = &gs[gs.len() - 1];
                let outer_ps: Vec<String> = gs[..gs.len() - 1].iter().flatten().cloned().collect();
                wrap_lams(&outer_ps, Expr::Rec(nm.into(), Box::new(wrap_lams(last_g, val_d))))
            }
        } else {
            let flat: Vec<String> = gs.into_iter().flatten().collect();
            wrap_lams(&flat, val_d)
        }
    } else if is_rec {
        Expr::Rec(nm.into(), Box::new(val_d))
    } else {
        val_d
    }
}

fn build_list_cons_arm(cur_e: Expr, elems: &[Slot], has_spread: bool, th_e: Expr, el_e: Expr) -> Expr {
    if elems.is_empty() {
        if has_spread {
            th_e
        } else {
            Expr::If(
                Box::new(Expr::App(Box::new(Expr::Var("is_leaf".into())), Box::new(cur_e))),
                Box::new(th_e),
                Box::new(el_e),
            )
        }
    } else if elems.len() == 1 && has_spread {
        match &elems[0] {
            Slot::Name(s) if s == "_" => th_e,
            Slot::Name(s) => Expr::Let(s.clone(), Box::new(cur_e), Box::new(th_e)),
            Slot::Tup(sub) => wrap_let_pair_slots(sub, cur_e, th_e),
        }
    } else {
        let next_e = Expr::Field(Box::new(cur_e.clone()), "snd".into());
        let inner = build_list_cons_arm(next_e, &elems[1..], has_spread, th_e, el_e.clone());
        let bound_inner = match &elems[0] {
            Slot::Name(s) if s == "_" => inner,
            Slot::Name(s) => Expr::Let(
                s.clone(),
                Box::new(Expr::Field(Box::new(cur_e.clone()), "fst".into())),
                Box::new(inner),
            ),
            Slot::Tup(sub) => {
                wrap_let_pair_slots(sub, Expr::Field(Box::new(cur_e.clone()), "fst".into()), inner)
            }
        };
        Expr::If(
            Box::new(Expr::App(Box::new(Expr::Var("is_fork".into())), Box::new(cur_e))),
            Box::new(bound_inner),
            Box::new(el_e),
        )
    }
}

fn desugar_pat_branch(sv: &str, pat: &Pat, th_e: Expr, el_e: Expr) -> Expr {
    let sv_e = Expr::Var(sv.into());
    match &pat.kind {
        PatKind::LitNum(n) => {
            let cond = if *n == 0 {
                Expr::App(Box::new(Expr::Var("is_leaf".into())), Box::new(sv_e))
            } else {
                Expr::BinOp("==".into(), Box::new(sv_e), Box::new(Expr::Num(*n)))
            };
            Expr::If(Box::new(cond), Box::new(th_e), Box::new(el_e))
        }
        PatKind::LitStr(s) => Expr::If(
            Box::new(Expr::BinOp("==".into(), Box::new(sv_e), Box::new(Expr::Str(s.clone())))),
            Box::new(th_e),
            Box::new(el_e),
        ),
        PatKind::ListNil => Expr::If(
            Box::new(Expr::App(Box::new(Expr::Var("is_leaf".into())), Box::new(sv_e))),
            Box::new(th_e),
            Box::new(el_e),
        ),
        PatKind::ListCons(has_spread) => {
            let elems = pat.binders.as_deref().unwrap_or(&[]);
            build_list_cons_arm(sv_e, elems, *has_spread, th_e, el_e)
        }
        PatKind::Ctor { full, short } => match short.as_str() {
            "_" => th_e,
            "succ" if pat.binders.as_ref().is_some_and(|b| !b.is_empty()) => {
                let b0 = &pat.binders.as_ref().unwrap()[0];
                let body = match b0 {
                    Slot::Name(s) if s == "_" => th_e,
                    Slot::Name(s) => Expr::Let(
                        s.clone(),
                        Box::new(Expr::App(Box::new(Expr::Var("stem_child".into())), Box::new(sv_e.clone()))),
                        Box::new(th_e),
                    ),
                    Slot::Tup(sub) => wrap_let_pair_slots(
                        sub,
                        Expr::App(Box::new(Expr::Var("stem_child".into())), Box::new(sv_e.clone())),
                        th_e,
                    ),
                };
                Expr::If(
                    Box::new(Expr::App(Box::new(Expr::Var("is_stem".into())), Box::new(sv_e))),
                    Box::new(body),
                    Box::new(el_e),
                )
            }
            "Leaf" => Expr::If(
                Box::new(Expr::App(Box::new(Expr::Var("is_leaf".into())), Box::new(sv_e))),
                Box::new(th_e),
                Box::new(el_e),
            ),
            "Stem" => {
                let body = match pat.binders.as_deref() {
                    Some(bs) if !bs.is_empty() => wrap_let_pairs(
                        bs,
                        Expr::App(Box::new(Expr::Var("stem_child".into())), Box::new(sv_e.clone())),
                        th_e,
                    ),
                    _ => th_e,
                };
                Expr::If(
                    Box::new(Expr::App(Box::new(Expr::Var("is_stem".into())), Box::new(sv_e))),
                    Box::new(body),
                    Box::new(el_e),
                )
            }
            "Fork" => {
                let body = match pat.binders.as_deref() {
                    Some(bs) if !bs.is_empty() => wrap_let_pairs(bs, sv_e.clone(), th_e),
                    _ => th_e,
                };
                Expr::If(
                    Box::new(Expr::App(Box::new(Expr::Var("is_fork".into())), Box::new(sv_e))),
                    Box::new(body),
                    Box::new(el_e),
                )
            }
            _ => {
                let eq_tag = Expr::BinOp(
                    "==".into(),
                    Box::new(Expr::Field(Box::new(sv_e.clone()), "fst".into())),
                    Box::new(Expr::TagLit { full: full.clone(), short: short.clone() }),
                );
                let cond = Expr::BinOp(
                    "&&".into(),
                    Box::new(Expr::App(Box::new(Expr::Var("is_fork".into())), Box::new(sv_e.clone()))),
                    Box::new(eq_tag),
                );
                let body = match pat.binders.as_deref() {
                    Some(bs) if !bs.is_empty() => {
                        wrap_let_pairs(bs, Expr::Field(Box::new(sv_e), "snd".into()), th_e)
                    }
                    _ => th_e,
                };
                Expr::If(Box::new(cond), Box::new(body), Box::new(el_e))
            }
        },
    }
}

fn fold_match_arms(sv: &str, arms: &[(Pat, Expr)]) -> Expr {
    if arms.is_empty() {
        return Expr::Leaf;
    }
    let (pat, body) = &arms[0];
    if matches!(&pat.kind, PatKind::Ctor { short, .. } if short == "_") {
        return body.clone();
    }
    let el = if arms.len() == 1 { Expr::Leaf } else { fold_match_arms(sv, &arms[1..]) };
    desugar_pat_branch(sv, pat, body.clone(), el)
}

fn fold_tuple(es: &[Expr]) -> Expr {
    match es {
        [] => Expr::Leaf,
        [x] => x.clone(),
        [x, rest @ ..] => Expr::App(
            Box::new(Expr::App(Box::new(Expr::Sugar("pair".into())), Box::new(x.clone()))),
            Box::new(fold_tuple(rest)),
        ),
    }
}

fn has_try(e: &Expr) -> bool {
    matches!(e, Expr::TryBind(..) | Expr::TryIf(..))
}

fn try_plug<F>(e: Expr, wrap: F) -> Expr
where
    F: Fn(Expr) -> Expr + Clone,
{
    match e {
        Expr::TryBind(nm, val, rest) => Expr::TryBind(nm, val, Box::new(try_plug(*rest, wrap))),
        Expr::TryIf(c, a, b) => Expr::TryIf(c, Box::new(try_plug(*a, wrap.clone())), Box::new(try_plug(*b, wrap))),
        other => wrap(other),
    }
}

fn desugar_expr(e: Expr) -> Expr {
    match e {
        Expr::Leaf | Expr::Lit(_) | Expr::Num(_) | Expr::Str(_) | Expr::Var(_) | Expr::Sugar(_) | Expr::TagLit { .. } => e,
        Expr::Try(inner) => {
            let d = desugar_expr(*inner);
            try_plug(d, |v| Expr::TryBind("__try_v".into(), Box::new(v), Box::new(Expr::Var("__try_v".into()))))
        }
        Expr::TryBind(nm, v, b) => Expr::TryBind(nm, Box::new(desugar_expr(*v)), Box::new(desugar_expr(*b))),
        Expr::TryIf(c, th, el) => Expr::TryIf(Box::new(desugar_expr(*c)), Box::new(desugar_expr(*th)), Box::new(desugar_expr(*el))),
        Expr::Match(scrut, arms) => {
            let arms_d: Vec<(Pat, Expr)> = arms.into_iter().map(|(p, b)| (p, desugar_expr(b))).collect();
            Expr::Match(Box::new(desugar_expr(*scrut)), arms_d)
        }
        Expr::IfLet(pat, scrut, th, el) => {
            let wc = Pat { kind: PatKind::Ctor { full: "_".into(), short: "_".into() }, binders: None };
            Expr::Match(
                Box::new(desugar_expr(*scrut)),
                vec![(pat, desugar_expr(*th)), (wc, desugar_expr(*el))],
            )
        }
        Expr::Tuple(es) => {
            let ds: Vec<Expr> = es.into_iter().map(desugar_expr).collect();
            fold_tuple(&ds)
        }
        Expr::LetTup(nms, v, b) => {
            let vd = desugar_expr(*v);
            let bd = desugar_expr(*b);
            if has_try(&vd) {
                try_plug(vd, |inner| wrap_let_pairs(&nms, inner, bd.clone()))
            } else {
                wrap_let_pairs(&nms, vd, bd)
            }
        }
        Expr::IncDec(nm, op, b) => {
            let bop = if op == "++" { "+" } else { "-" };
            Expr::Let(
                nm.clone(),
                Box::new(Expr::BinOp(bop.into(), Box::new(Expr::Var(nm)), Box::new(Expr::Num(1)))),
                Box::new(desugar_expr(*b)),
            )
        }
        Expr::ImplicitBinder(ps, body) => {
            let mut cur = desugar_expr(*body);
            for p in ps.into_iter().rev() {
                cur = Expr::App(
                    Box::new(Expr::Sugar("Implicit".into())),
                    Box::new(Expr::Lam(p, Box::new(cur))),
                );
            }
            cur
        }
        Expr::ArrowDef { is_rec, opt_ty, val } => {
            let opt_d = opt_ty.map(|t| desugar_expr(*t));
            lower_arrow_def("__anon", is_rec, opt_d.as_ref(), desugar_expr(*val))
        }
        Expr::App(f, x) => {
            let fd = desugar_expr(*f);
            let xd = desugar_expr(*x);
            try_plug(fd, |fv| try_plug(xd.clone(), |xv| Expr::App(Box::new(fv.clone()), Box::new(xv))))
        }
        Expr::Lam(n, b) => Expr::Lam(n, Box::new(desugar_expr(*b))),
        Expr::Rec(n, b) => Expr::Rec(n, Box::new(desugar_expr(*b))),
        Expr::Let(n, v, b) => {
            let vd = match *v {
                Expr::ArrowDef { is_rec, opt_ty, val } => {
                    let opt_d = opt_ty.map(|t| desugar_expr(*t));
                    lower_arrow_def(&n, is_rec, opt_d.as_ref(), desugar_expr(*val))
                }
                other => desugar_expr(other),
            };
            let bd = desugar_expr(*b);
            match vd {
                Expr::TryBind(tnm, tval, trest) if matches!(*trest, Expr::Var(ref vn) if vn == &tnm) => {
                    Expr::TryBind(n, tval, Box::new(bd))
                }
                other if has_try(&other) => {
                    try_plug(other, |inner| Expr::Let(n.clone(), Box::new(inner), Box::new(bd.clone())))
                }
                other => Expr::Let(n, Box::new(other), Box::new(bd)),
            }
        }
        Expr::LetPair(a, b, v, body) => {
            let vd = desugar_expr(*v);
            let bd = desugar_expr(*body);
            if has_try(&vd) {
                try_plug(vd, |inner| Expr::LetPair(a.clone(), b.clone(), Box::new(inner), Box::new(bd.clone())))
            } else {
                Expr::LetPair(a, b, Box::new(vd), Box::new(bd))
            }
        }
        Expr::If(c, th, el) => {
            let cd = desugar_expr(*c);
            let thd = desugar_expr(*th);
            let eld = desugar_expr(*el);
            let branch_try = has_try(&thd) || has_try(&eld);
            try_plug(cd, |cv| {
                if branch_try {
                    Expr::TryIf(Box::new(cv), Box::new(thd.clone()), Box::new(eld.clone()))
                } else {
                    Expr::If(Box::new(cv), Box::new(thd.clone()), Box::new(eld.clone()))
                }
            })
        }
        Expr::BinOp(op, l, r) => {
            let ld = desugar_expr(*l);
            let rd = desugar_expr(*r);
            try_plug(ld, |lv| try_plug(rd.clone(), |rv| Expr::BinOp(op.clone(), Box::new(lv.clone()), Box::new(rv))))
        }
        Expr::Pipe(a, b) => {
            let ad = desugar_expr(*a);
            let bd = desugar_expr(*b);
            try_plug(ad, |av| try_plug(bd.clone(), |bv| Expr::Pipe(Box::new(av.clone()), Box::new(bv))))
        }
        Expr::Field(r, f) => {
            let rd = desugar_expr(*r);
            try_plug(rd, |rv| Expr::Field(Box::new(rv), f.clone()))
        }
        Expr::List(es) => Expr::List(es.into_iter().map(desugar_expr).collect()),
        Expr::ListSpread(es, tl) => {
            Expr::ListSpread(es.into_iter().map(desugar_expr).collect(), Box::new(desugar_expr(*tl)))
        }
        Expr::Record(fs) => {
            Expr::Record(fs.into_iter().map(|(k, v)| (k, desugar_expr(v))).collect())
        }
        Expr::RecordUpdate(base, fs) => Expr::RecordUpdate(
            Box::new(desugar_expr(*base)),
            fs.into_iter().map(|(k, v)| (k, desugar_expr(v))).collect(),
        ),
        Expr::RecType(fs) => Expr::RecType(
            fs.into_iter()
                .map(|f| RecTypeField {
                    name: f.name,
                    ty: f.ty.map(desugar_expr),
                    default: f.default.map(desugar_expr),
                })
                .collect(),
        ),
        Expr::SumType(vs) => Expr::SumType(
            vs.into_iter()
                .map(|(hd, args)| {
                    let hd1 = match hd {
                        SumVarHead::EffOp { name, field_names, ret_ty } => SumVarHead::EffOp {
                            name,
                            field_names,
                            ret_ty: Box::new(desugar_expr(*ret_ty)),
                        },
                        other => other,
                    };
                    (hd1, args.into_iter().map(desugar_expr).collect())
                })
                .collect(),
        ),
        Expr::Use { path, is_raw, fills } => Expr::Use {
            path,
            is_raw,
            fills: fills.map(|fs| fs.into_iter().map(|(k, v)| (k, desugar_expr(v))).collect()),
        },
        Expr::Ann(x, ty) => Expr::Ann(Box::new(desugar_expr(*x)), Box::new(desugar_expr(*ty))),
        Expr::Arrow(a, b) => Expr::Arrow(Box::new(desugar_expr(*a)), Box::new(desugar_expr(*b))),
        Expr::Pi { name, dom, cod, is_end } => Expr::Pi {
            name,
            dom: Box::new(desugar_expr(*dom)),
            cod: Box::new(desugar_expr(*cod)),
            is_end,
        },
    }
}

// ── Mutual block desugaring (exact mirror of `desugar_mutual.disp`) ──────────

fn mut_pair(a: Expr, b: Expr) -> Expr {
    Expr::App(Box::new(Expr::App(Box::new(Expr::Var("pair".into())), Box::new(a))), Box::new(b))
}

fn mut_false() -> Expr {
    Expr::App(Box::new(Expr::Leaf), Box::new(Expr::Leaf))
}

fn mut_assign_tags(n: usize) -> Vec<Expr> {
    if n <= 1 {
        vec![Expr::Leaf]
    } else if n == 2 {
        vec![Expr::Leaf, mut_false()]
    } else {
        let half = n / 2;
        let mut out: Vec<Expr> =
            mut_assign_tags(half).into_iter().map(|x| mut_pair(Expr::Leaf, x)).collect();
        out.extend(mut_assign_tags(n - half).into_iter().map(|x| mut_pair(mut_false(), x)));
        out
    }
}

fn mut_build_dispatch(branches: &[Expr], tag_e: Expr) -> Expr {
    if branches.len() == 1 {
        branches[0].clone()
    } else if branches.len() == 2 {
        Expr::If(Box::new(tag_e), Box::new(branches[0].clone()), Box::new(branches[1].clone()))
    } else {
        let half = branches.len() / 2;
        let cond = Expr::Field(Box::new(tag_e.clone()), "fst".into());
        let rest = Expr::Field(Box::new(tag_e), "snd".into());
        let th = mut_build_dispatch(&branches[..half], rest.clone());
        let el = mut_build_dispatch(&branches[half..], rest);
        Expr::If(Box::new(cond), Box::new(th), Box::new(el))
    }
}

fn mut_pack_args(args: &[Expr]) -> Expr {
    if args.len() == 1 {
        args[0].clone()
    } else {
        mut_pair(args[0].clone(), mut_pack_args(&args[1..]))
    }
}

fn mut_make_call(mut_nm: &str, tag_e: &Expr, args: &[Expr]) -> Expr {
    Expr::App(
        Box::new(Expr::Var(mut_nm.into())),
        Box::new(mut_pair(tag_e.clone(), mut_pack_args(args))),
    )
}

fn mut_make_wrapper(mut_nm: &str, tag_e: &Expr, arity: usize) -> Expr {
    let nms: Vec<String> = (0..arity).map(|i| format!("__ma{i}")).collect();
    let vars: Vec<Expr> = nms.iter().map(|n| Expr::Var(n.clone())).collect();
    wrap_lams(&nms, mut_make_call(mut_nm, tag_e, &vars))
}

fn mut_peel_lams(mut e: Expr) -> (Vec<String>, Expr) {
    let mut ps = Vec::new();
    while let Expr::Lam(n, b) = e {
        ps.push(n);
        e = *b;
    }
    (ps, e)
}

fn mut_flatten_app(e: &Expr, acc: &mut Vec<Expr>) -> Expr {
    if let Expr::App(f, x) = e {
        let hd = mut_flatten_app(f, acc);
        acc.push(x.as_ref().clone());
        hd
    } else {
        e.clone()
    }
}

fn mut_subst(targets: &FxHashMap<String, (usize, Expr)>, sh: &FxHashSet<String>, e: Expr) -> Expr {
    match e {
        Expr::Leaf
        | Expr::Num(_)
        | Expr::Str(_)
        | Expr::Lit(_)
        | Expr::Sugar(_)
        | Expr::TagLit { .. }
        | Expr::Use { .. }
        | Expr::SumType(_)
        | Expr::RecType(_) => e,
        Expr::Var(ref nm) => {
            if sh.contains(nm) {
                e
            } else if let Some((arity, tag_e)) = targets.get(nm) {
                mut_make_wrapper("__mut", tag_e, *arity)
            } else {
                e
            }
        }
        Expr::App(f, x) => {
            let full = Expr::App(f, x);
            let mut args = Vec::new();
            let hd = mut_flatten_app(&full, &mut args);
            if let Expr::Var(ref hnm) = hd {
                if !sh.contains(hnm) {
                    if let Some((arity, tag_e)) = targets.get(hnm) {
                        let rw: Vec<Expr> = args.into_iter().map(|a| mut_subst(targets, sh, a)).collect();
                        return if *arity <= rw.len() {
                            wrap_apps(
                                mut_make_call("__mut", tag_e, &rw[..*arity]),
                                rw[*arity..].to_vec(),
                            )
                        } else {
                            let extra_nms: Vec<String> =
                                (rw.len()..*arity).map(|i| format!("__ma{i}")).collect();
                            let mut all = rw;
                            all.extend(extra_nms.iter().map(|n| Expr::Var(n.clone())));
                            wrap_lams(&extra_nms, mut_make_call("__mut", tag_e, &all))
                        };
                    }
                }
            }
            if let Expr::App(f2, x2) = full {
                Expr::App(Box::new(mut_subst(targets, sh, *f2)), Box::new(mut_subst(targets, sh, *x2)))
            } else {
                unreachable!()
            }
        }
        Expr::Lam(nm, b) => {
            let mut sh1 = sh.clone();
            sh1.insert(nm.clone());
            Expr::Lam(nm, Box::new(mut_subst(targets, &sh1, *b)))
        }
        Expr::Rec(nm, b) => {
            let mut sh1 = sh.clone();
            sh1.insert(nm.clone());
            Expr::Rec(nm, Box::new(mut_subst(targets, &sh1, *b)))
        }
        Expr::Let(nm, v, b) => {
            let v1 = mut_subst(targets, sh, *v);
            let mut sh1 = sh.clone();
            sh1.insert(nm.clone());
            Expr::Let(nm, Box::new(v1), Box::new(mut_subst(targets, &sh1, *b)))
        }
        Expr::Try(inner) => Expr::Try(Box::new(mut_subst(targets, sh, *inner))),
        Expr::TryBind(nm, v, b) => {
            let v1 = mut_subst(targets, sh, *v);
            let mut sh1 = sh.clone();
            sh1.insert(nm.clone());
            Expr::TryBind(nm, Box::new(v1), Box::new(mut_subst(targets, &sh1, *b)))
        }
        Expr::TryIf(c, th, el) => Expr::TryIf(
            Box::new(mut_subst(targets, sh, *c)),
            Box::new(mut_subst(targets, sh, *th)),
            Box::new(mut_subst(targets, sh, *el)),
        ),
        Expr::LetPair(a, b, v, body) => {
            let v1 = mut_subst(targets, sh, *v);
            let mut sh1 = sh.clone();
            sh1.insert(a.clone());
            sh1.insert(b.clone());
            Expr::LetPair(a, b, Box::new(v1), Box::new(mut_subst(targets, &sh1, *body)))
        }
        Expr::If(c, th, el) => Expr::If(
            Box::new(mut_subst(targets, sh, *c)),
            Box::new(mut_subst(targets, sh, *th)),
            Box::new(mut_subst(targets, sh, *el)),
        ),
        Expr::Match(scrut, arms) => {
            let s1 = mut_subst(targets, sh, *scrut);
            let a1 = arms
                .into_iter()
                .map(|(pat, body)| {
                    let mut sh1 = sh.clone();
                    if let Some(bs) = &pat.binders {
                        fn add_slots(slots: &[Slot], set: &mut FxHashSet<String>) {
                            for s in slots {
                                match s {
                                    Slot::Name(n) if n != "_" => { set.insert(n.clone()); }
                                    Slot::Tup(sub) => add_slots(sub, set),
                                    _ => {}
                                }
                            }
                        }
                        add_slots(bs, &mut sh1);
                    }
                    (pat, mut_subst(targets, &sh1, body))
                })
                .collect();
            Expr::Match(Box::new(s1), a1)
        }
        Expr::BinOp(op, l, r) => {
            Expr::BinOp(op, Box::new(mut_subst(targets, sh, *l)), Box::new(mut_subst(targets, sh, *r)))
        }
        Expr::Pipe(a, b) => {
            Expr::Pipe(Box::new(mut_subst(targets, sh, *a)), Box::new(mut_subst(targets, sh, *b)))
        }
        Expr::Field(r, f) => Expr::Field(Box::new(mut_subst(targets, sh, *r)), f),
        Expr::List(es) => Expr::List(es.into_iter().map(|x| mut_subst(targets, sh, x)).collect()),
        Expr::ListSpread(es, tl) => Expr::ListSpread(
            es.into_iter().map(|x| mut_subst(targets, sh, x)).collect(),
            Box::new(mut_subst(targets, sh, *tl)),
        ),
        Expr::Record(fs) => {
            Expr::Record(fs.into_iter().map(|(k, v)| (k, mut_subst(targets, sh, v))).collect())
        }
        Expr::RecordUpdate(base, fs) => Expr::RecordUpdate(
            Box::new(mut_subst(targets, sh, *base)),
            fs.into_iter().map(|(k, v)| (k, mut_subst(targets, sh, v))).collect(),
        ),
        Expr::Ann(x, ty) => {
            Expr::Ann(Box::new(mut_subst(targets, sh, *x)), Box::new(mut_subst(targets, sh, *ty)))
        }
        Expr::Arrow(a, b) => {
            Expr::Arrow(Box::new(mut_subst(targets, sh, *a)), Box::new(mut_subst(targets, sh, *b)))
        }
        Expr::Pi { name, dom, cod, is_end } => {
            let d1 = mut_subst(targets, sh, *dom);
            let mut sh1 = sh.clone();
            sh1.insert(name.clone());
            Expr::Pi {
                name,
                dom: Box::new(d1),
                cod: Box::new(mut_subst(targets, &sh1, *cod)),
                is_end,
            }
        }
        other => other,
    }
}

fn flatten_mut_items(items: Vec<Item>, out: &mut Vec<Item>) {
    for it in items {
        match it {
            Item::ItemGroup(xs) | Item::RawBlock(xs) => flatten_mut_items(xs, out),
            other => out.push(other),
        }
    }
}

fn desugar_mutual_items(raw_items: Vec<Item>) -> Item {
    let mut items = Vec::new();
    flatten_mut_items(raw_items, &mut items);
    if items.is_empty() {
        return Item::ItemGroup(Vec::new());
    }
    if items.len() == 1 {
        let it = items.pop().unwrap();
        let it1 = match it {
            Item::Let { name, opt_ty, val } => {
                let v = if matches!(val, Expr::Rec(..)) { val } else { Expr::Rec(name.clone(), Box::new(val)) };
                Item::Let { name, opt_ty, val: v }
            }
            Item::Def { name, opt_ty, val } => {
                let v = if matches!(val, Expr::Rec(..)) { val } else { Expr::Rec(name.clone(), Box::new(val)) };
                Item::Def { name, opt_ty, val: v }
            }
            other => other,
        };
        return Item::ItemGroup(vec![it1]);
    }
    let tags = mut_assign_tags(items.len());
    let mut targets: FxHashMap<String, (usize, Expr)> = FxHashMap::default();
    struct MEntry {
        is_let: bool,
        name: String,
        opt_ty: Option<Expr>,
        is_pf: bool,
        ps: Vec<String>,
        body: Expr,
        arity: usize,
        tag_e: Expr,
    }
    let mut entries = Vec::with_capacity(items.len());
    for (it, tag_e) in items.into_iter().zip(tags) {
        let (is_let, name, opt_ty, val0) = match it {
            Item::Let { name, opt_ty, val } => (true, name, opt_ty, val),
            Item::Def { name, opt_ty, val } => (false, name, opt_ty, val),
            _ => continue,
        };
        let val1 = match val0 {
            Expr::Rec(ref rnm, ref rb) if rnm == &name => (**rb).clone(),
            other => other,
        };
        let (ps, body) = mut_peel_lams(val1);
        let is_pf = ps.is_empty();
        let arity = if is_pf { 1 } else { ps.len() };
        targets.insert(name.clone(), (arity, tag_e.clone()));
        entries.push(MEntry { is_let, name, opt_ty, is_pf, ps, body, arity, tag_e });
    }
    let first_nm = entries[0].name.clone();
    let mut_nm = format!("__mut_{first_nm}");
    let mut b_decls = Vec::with_capacity(entries.len());
    let mut b_calls = Vec::with_capacity(entries.len());
    for (idx, e) in entries.iter().enumerate() {
        let br = if e.is_pf {
            Expr::App(
                Box::new(mut_subst(&targets, &FxHashSet::default(), e.body.clone())),
                Box::new(Expr::Var("__marg".into())),
            )
        } else {
            let sh: FxHashSet<String> = e.ps.iter().cloned().collect();
            let slots: Vec<Slot> = e.ps.iter().cloned().map(Slot::Name).collect();
            wrap_let_pair_slots(&slots, Expr::Var("__marg".into()), mut_subst(&targets, &sh, e.body.clone()))
        };
        let bnm = format!("{mut_nm}_b{idx}");
        let bfn = Expr::Lam("__mut".into(), Box::new(Expr::Lam("__marg".into(), Box::new(br))));
        b_decls.push(Item::Let { name: bnm.clone(), opt_ty: None, val: bfn });
        b_calls.push(Expr::App(
            Box::new(Expr::App(Box::new(Expr::Var(bnm)), Box::new(Expr::Var(mut_nm.clone())))),
            Box::new(Expr::Var("__marg".into())),
        ));
    }
    let disp = mut_build_dispatch(&b_calls, Expr::Field(Box::new(Expr::Var("__mcall".into())), "fst".into()));
    let body = Expr::Let(
        "__marg".into(),
        Box::new(Expr::Field(Box::new(Expr::Var("__mcall".into())), "snd".into())),
        Box::new(disp),
    );
    let mut_decl = Item::Let {
        name: mut_nm.clone(),
        opt_ty: None,
        val: Expr::Rec(mut_nm.clone(), Box::new(Expr::Lam("__mcall".into(), Box::new(body)))),
    };
    let mut out = b_decls;
    out.push(mut_decl);
    for e in entries {
        let w = mut_make_wrapper(&mut_nm, &e.tag_e, e.arity);
        if e.is_let {
            out.push(Item::Let { name: e.name, opt_ty: e.opt_ty, val: w });
        } else {
            out.push(Item::Def { name: e.name, opt_ty: e.opt_ty, val: w });
        }
    }
    Item::ItemGroup(out)
}

fn prefix_impl_items(ns: &str, items: Vec<Item>) -> Vec<Item> {
    items
        .into_iter()
        .map(|it| match it {
            Item::RawBlock(xs) => Item::RawBlock(prefix_impl_items(ns, xs)),
            Item::ItemGroup(xs) => Item::ItemGroup(prefix_impl_items(ns, xs)),
            Item::Def { name, opt_ty, val } => {
                let full = format!("{ns}.{name}");
                let val1 = match val {
                    Expr::Rec(rnm, rb) => Expr::Rec(
                        full.clone(),
                        Box::new(Expr::Let(rnm, Box::new(Expr::Var(full.clone())), rb)),
                    ),
                    other => other,
                };
                Item::Def { name: full, opt_ty, val: val1 }
            }
            Item::GuardDef { guard, name, opt_ty, val } => {
                let full = format!("{ns}.{name}");
                let val1 = match val {
                    Expr::Rec(rnm, rb) => Expr::Rec(
                        full.clone(),
                        Box::new(Expr::Let(rnm, Box::new(Expr::Var(full.clone())), rb)),
                    ),
                    other => other,
                };
                Item::GuardDef { guard, name: full, opt_ty, val: val1 }
            }
            other => other,
        })
        .collect()
}

fn mk_pos_pair_expr(nms: &[String]) -> Expr {
    match nms {
        [] => Expr::Leaf,
        [x] => Expr::Var(x.clone()),
        [x, rest @ ..] => Expr::App(
            Box::new(Expr::App(Box::new(Expr::Var("pair".into())), Box::new(Expr::Var(x.clone())))),
            Box::new(mk_pos_pair_expr(rest)),
        ),
    }
}

fn mk_pos_get_expr(idx: usize, total: usize, cur: Expr) -> Expr {
    if total <= 1 {
        cur
    } else if idx == 0 {
        Expr::Field(Box::new(cur), "fst".into())
    } else {
        mk_pos_get_expr(idx - 1, total - 1, Expr::Field(Box::new(cur), "snd".into()))
    }
}

fn desugar_binding_val(nm: &str, v: Expr) -> Expr {
    match v {
        Expr::ArrowDef { is_rec, opt_ty, val } => {
            let opt_d = opt_ty.map(|t| desugar_expr(*t));
            lower_arrow_def(nm, is_rec, opt_d.as_ref(), desugar_expr(*val))
        }
        other => desugar_expr(other),
    }
}

fn desugar_items(items: Vec<Item>) -> Vec<Item> {
    items
        .into_iter()
        .map(|it| match it {
            Item::RawBlock(xs) => Item::RawBlock(desugar_items(xs)),
            Item::ItemGroup(xs) => Item::ItemGroup(desugar_items(xs)),
            Item::MutualBlock(xs) => desugar_mutual_items(desugar_items(xs)),
            Item::ImplBlock(ns, xs) => Item::ItemGroup(prefix_impl_items(&ns, desugar_items(xs))),
            Item::RecordDecl { ctor, ty_name, fields } => {
                let ctor_fn = wrap_lams(&fields, mk_pos_pair_expr(&fields));
                let mut out = vec![Item::Def { name: ctor, opt_ty: None, val: ctor_fn }];
                let total = fields.len();
                for (idx, fnm) in fields.iter().enumerate() {
                    let gfn = Expr::Lam(
                        "__r".into(),
                        Box::new(mk_pos_get_expr(idx, total, Expr::Var("__r".into()))),
                    );
                    out.push(Item::Def { name: format!("{ty_name}.{fnm}"), opt_ty: None, val: gfn.clone() });
                    out.push(Item::Def { name: fnm.clone(), opt_ty: None, val: gfn });
                }
                Item::ItemGroup(out)
            }
            Item::DataDecl { name, params, variants } => {
                // Minimal desugaring matching `desugar.disp:desugar_data_decl`
                let vs: Vec<(String, Vec<(String, Expr)>)> = variants
                    .into_iter()
                    .map(|(cnm, fs)| (cnm, fs.into_iter().map(|(fnm, ft)| (fnm, desugar_expr(ft))).collect()))
                    .collect();
                let mut out = Vec::new();
                // Type constructor def
                let self_nm = if params.is_empty() { name.clone() } else { format!("__self_{name}") };
                let ctor_specs: Vec<Expr> = vs
                    .iter()
                    .map(|(cnm, fs)| {
                        let ftys: Vec<Expr> = fs.iter().map(|(_, ft)| ft.clone()).collect();
                        fold_tuple(&[Expr::Str(cnm.clone()), Expr::List(ftys)])
                    })
                    .collect();
                let adt_e = Expr::App(
                    Box::new(Expr::Sugar("ADT".into())),
                    Box::new(Expr::Lam(self_nm, Box::new(Expr::List(ctor_specs)))),
                );
                let ty_val = if params.is_empty() { adt_e } else { wrap_lams(&params, adt_e) };
                out.push(Item::Def { name: name.clone(), opt_ty: None, val: ty_val });
                for (cnm, fs) in &vs {
                    let payload = if fs.is_empty() {
                        Expr::Leaf
                    } else {
                        let fvs: Vec<Expr> = fs.iter().map(|(f, _)| Expr::Var(f.clone())).collect();
                        fold_tuple(&fvs)
                    };
                    let tagged = fold_tuple(&[Expr::Str(cnm.clone()), payload]);
                    let fnms: Vec<String> = fs.iter().map(|(f, _)| f.clone()).collect();
                    let cval = if fnms.is_empty() { tagged } else { wrap_lams(&fnms, tagged) };
                    out.push(Item::Def { name: cnm.clone(), opt_ty: None, val: cval });
                }
                Item::ItemGroup(out)
            }
            Item::Open(e) => Item::Open(desugar_expr(e)),
            Item::Export(e) => Item::Export(desugar_expr(e)),
            Item::Test(l, r) => Item::Test(desugar_expr(l), desugar_expr(r)),
            Item::Given { name, opt_ty, opt_df } => Item::Given {
                name,
                opt_ty: opt_ty.map(desugar_expr),
                opt_df: opt_df.map(desugar_expr),
            },
            Item::GuardDef { guard, name, opt_ty, val } => {
                let v = desugar_binding_val(&name, val);
                Item::GuardDef { guard: desugar_expr(guard), name, opt_ty: opt_ty.map(desugar_expr), val: v }
            }
            Item::Let { name, opt_ty, val } => {
                let v = desugar_binding_val(&name, val);
                Item::Let { name, opt_ty: opt_ty.map(desugar_expr), val: v }
            }
            Item::Def { name, opt_ty, val } => {
                let v = desugar_binding_val(&name, val);
                Item::Def { name, opt_ty: opt_ty.map(desugar_expr), val: v }
            }
        })
        .collect()
}

// ─── 5. Bracket abstraction (lib/frontend/bracket.disp) ─────────────────────

#[derive(Clone, Debug)]
pub enum Cir {
    Lit(u32),
    Var(String),
    App(Box<Cir>, Box<Cir>),
    Lam(String, Box<Cir>),
    S,
    K,
    I,
}

fn cir_contains_free(e: &Cir, name: &str) -> bool {
    match e {
        Cir::Lit(_) | Cir::S | Cir::K | Cir::I => false,
        Cir::Var(v) => v == name,
        Cir::App(f, x) => cir_contains_free(f, name) || cir_contains_free(x, name),
        Cir::Lam(x, b) => x != name && cir_contains_free(b, name),
    }
}

fn cir_collect_free_vars(e: &Cir, bound: &FxHashSet<String>, out: &mut Vec<String>, seen: &mut FxHashSet<String>) {
    match e {
        Cir::Lit(_) | Cir::S | Cir::K | Cir::I => {}
        Cir::Var(v) => {
            if !bound.contains(v) && seen.insert(v.clone()) {
                out.push(v.clone());
            }
        }
        Cir::App(f, x) => {
            cir_collect_free_vars(f, bound, out, seen);
            cir_collect_free_vars(x, bound, out, seen);
        }
        Cir::Lam(x, b) => {
            let mut b1 = bound.clone();
            b1.insert(x.clone());
            cir_collect_free_vars(b, &b1, out, seen);
        }
    }
}

fn abstract_name_go(name: &str, body: Cir) -> Result<Cir, Cir> {
    match body {
        Cir::Lit(_) | Cir::S | Cir::K | Cir::I => Err(body),
        Cir::Var(v) => {
            if v == name {
                Ok(Cir::I)
            } else {
                Err(Cir::Var(v))
            }
        }
        Cir::App(bf, bx) => {
            let rf = abstract_name_go(name, *bf);
            let rx = abstract_name_go(name, *bx);
            match (rf, rx) {
                (Err(f), Err(x)) => Err(Cir::App(Box::new(f), Box::new(x))),
                (Err(f), Ok(Cir::I)) => Ok(f),
                (rf, rx) => {
                    let af = match rf {
                        Ok(a) => a,
                        Err(f) => Cir::App(Box::new(Cir::K), Box::new(f)),
                    };
                    let ax = match rx {
                        Ok(a) => a,
                        Err(x) => Cir::App(Box::new(Cir::K), Box::new(x)),
                    };
                    if let Cir::App(ref aff, ref afx) = af {
                        if matches!(**aff, Cir::K) {
                            if matches!(ax, Cir::I) {
                                return Ok((**afx).clone());
                            }
                            if let Cir::App(ref axf, ref axx) = ax {
                                if matches!(**axf, Cir::K) {
                                    return Ok(Cir::App(
                                        Box::new(Cir::K),
                                        Box::new(Cir::App(afx.clone(), axx.clone())),
                                    ));
                                }
                            }
                        }
                    }
                    Ok(Cir::App(Box::new(Cir::App(Box::new(Cir::S), Box::new(af))), Box::new(ax)))
                }
            }
        }
        Cir::Lam(x, b) => {
            if x == name || !cir_contains_free(&b, name) {
                Err(Cir::Lam(x, b))
            } else {
                let inner = abstract_name(&x, *b);
                Ok(abstract_name(name, inner))
            }
        }
    }
}

fn abstract_name(name: &str, body: Cir) -> Cir {
    match abstract_name_go(name, body) {
        Ok(res) => res,
        Err(unchanged) => Cir::App(Box::new(Cir::K), Box::new(unchanged)),
    }
}

fn curry(xs: &[String], mut body: Cir) -> Cir {
    for x in xs.iter().rev() {
        body = abstract_name(x, body);
    }
    body
}

fn subst_flat(e: Cir, m: &FxHashMap<String, Cir>) -> Cir {
    match e {
        Cir::Var(ref n) => m.get(n).cloned().unwrap_or(e),
        Cir::App(f, x) => Cir::App(Box::new(subst_flat(*f, m)), Box::new(subst_flat(*x, m))),
        other => other,
    }
}

fn collect_binders(arena: &mut Arena, mut xs: Vec<String>, mut body: Cir) -> Cir {
    while let Some(x) = xs.last() {
        let can_eta = match &body {
            Cir::App(f, a) => matches!(a.as_ref(), Cir::Var(vn) if vn == x) && !cir_contains_free(f, x),
            _ => false,
        };
        if can_eta {
            if let Cir::App(f, _) = body {
                body = *f;
            }
            xs.pop();
        } else {
            break;
        }
    }
    let mut used = Vec::new();
    let mut seen = FxHashSet::default();
    for x in xs.iter().rev() {
        if seen.insert(x.clone()) && cir_contains_free(&body, x) {
            used.push(x.clone());
        }
    }
    used.reverse();
    if used.len() < 2 {
        return curry(&xs, body);
    }
    let tri = arena.fork(LEAF_ID, LEAF_ID);
    let i_tree = arena.fork(tri, LEAF_ID);
    let k_tree = arena.stem(LEAF_ID);
    let proj_fst = arena.fork(tri, k_tree);
    let ki_tree = arena.fork(LEAF_ID, i_tree);
    let proj_snd = arena.fork(tri, ki_tree);
    let env_nm = "__stage0_env";
    let mut read: FxHashMap<String, Cir> = FxHashMap::default();
    fn pack(
        used: &[String],
        env_nm: &str,
        proj_fst: u32,
        proj_snd: u32,
        access: Cir,
        read: &mut FxHashMap<String, Cir>,
    ) -> Cir {
        if used.len() == 1 {
            read.insert(used[0].clone(), access);
            return Cir::Var(used[0].clone());
        }
        let mid = used.len() / 2;
        let l = pack(
            &used[..mid],
            env_nm,
            proj_fst,
            proj_snd,
            Cir::App(Box::new(Cir::Lit(proj_fst)), Box::new(access.clone())),
            read,
        );
        let r = pack(
            &used[mid..],
            env_nm,
            proj_fst,
            proj_snd,
            Cir::App(Box::new(Cir::Lit(proj_snd)), Box::new(access)),
            read,
        );
        Cir::App(Box::new(Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(l))), Box::new(r))
    }
    let tuple = pack(&used, env_nm, proj_fst, proj_snd, Cir::Var(env_nm.into()), &mut read);
    let body_fn = abstract_name(env_nm, subst_flat(body, &read));
    curry(&xs, Cir::App(Box::new(body_fn), Box::new(tuple)))
}

fn eliminate_lams(arena: &mut Arena, e: Cir) -> Cir {
    match e {
        Cir::Lit(_) | Cir::Var(_) | Cir::S | Cir::K | Cir::I => e,
        Cir::App(f, x) => {
            let f1 = eliminate_lams(arena, *f);
            let x1 = eliminate_lams(arena, *x);
            Cir::App(Box::new(f1), Box::new(x1))
        }
        Cir::Lam(..) => {
            let mut xs = Vec::new();
            let mut cur = e;
            while let Cir::Lam(x, b) = cur {
                xs.push(x);
                cur = *b;
            }
            let body = eliminate_lams(arena, cur);
            if xs.len() >= 7 {
                collect_binders(arena, xs, body)
            } else {
                curry(&xs, body)
            }
        }
    }
}

fn cir_to_tree(arena: &mut Arena, e: &Cir, budget: &mut i64) -> Result<u32, String> {
    match e {
        Cir::Lit(h) => Ok(*h),
        Cir::Var(v) => Err(format!("stage0: unresolved free variable '{v}'")),
        Cir::I => {
            let ff = arena.fork(LEAF_ID, LEAF_ID);
            Ok(arena.fork(ff, LEAF_ID))
        }
        Cir::K => Ok(arena.stem(LEAF_ID)),
        Cir::S => {
            let ff = arena.fork(LEAF_ID, LEAF_ID);
            let s = arena.stem(ff);
            Ok(arena.fork(s, LEAF_ID))
        }
        Cir::Lam(x, _) => Err(format!("stage0: unexpected lambda for '{x}'")),
        Cir::App(f, x) => {
            if let Cir::App(ff, fx) = f.as_ref() {
                if matches!(**ff, Cir::S) {
                    let a = cir_to_tree(arena, fx, budget)?;
                    let b = cir_to_tree(arena, x, budget)?;
                    let sa = arena.stem(a);
                    return Ok(arena.fork(sa, b));
                }
                if matches!(**ff, Cir::K) {
                    return cir_to_tree(arena, fx, budget);
                }
            }
            if matches!(**f, Cir::K) {
                let a = cir_to_tree(arena, x, budget)?;
                return Ok(arena.fork(LEAF_ID, a));
            }
            if matches!(**f, Cir::I) {
                return cir_to_tree(arena, x, budget);
            }
            if matches!(**f, Cir::S) {
                let a = cir_to_tree(arena, x, budget)?;
                let s1 = arena.stem(a);
                return Ok(arena.stem(s1));
            }
            let ft = cir_to_tree(arena, f, budget)?;
            let xt = cir_to_tree(arena, x, budget)?;
            arena.reduce(ft, xt, budget).map_err(|_| "stage0: reduction budget/loop".into())
        }
    }
}

/// Encode a Stage-0 `Cir` directly into the pure-Disp `PreCir` representation
/// (`CLit(v) | CVar(nm) | CApp(f, x) | CLam(nm, b) | CS | CK | CI`) consumed by `lib/legacy_compiler/flywheel/core_extract.disp`.
pub(crate) fn encode_cir_to_precir(arena: &mut Arena, c: &Cir) -> u32 {
    match c {
        Cir::Lit(h) => {
            let tag = arena.encode_disp_string("CLit");
            arena.fork(tag, *h)
        }
        Cir::Var(nm) => {
            let tag = arena.encode_disp_string("CVar");
            let s = arena.encode_disp_string(nm);
            arena.fork(tag, s)
        }
        Cir::App(f, x) => {
            let tag = arena.encode_disp_string("CApp");
            let fc = encode_cir_to_precir(arena, f);
            let xc = encode_cir_to_precir(arena, x);
            let p = arena.fork(fc, xc);
            arena.fork(tag, p)
        }
        Cir::Lam(nm, b) => {
            let tag = arena.encode_disp_string("CLam");
            let s = arena.encode_disp_string(nm);
            let bc = encode_cir_to_precir(arena, b);
            let p = arena.fork(s, bc);
            arena.fork(tag, p)
        }
        Cir::S => {
            let tag = arena.encode_disp_string("CS");
            arena.fork(tag, LEAF_ID)
        }
        Cir::K => {
            let tag = arena.encode_disp_string("CK");
            arena.fork(tag, LEAF_ID)
        }
        Cir::I => {
            let tag = arena.encode_disp_string("CI");
            arena.fork(tag, LEAF_ID)
        }
    }
}

/// Encode a `core_map` (`&[(Tree, Cir)]`) into a Disp `List(Pair(Tree, PreCir))`.
pub(crate) fn encode_core_map_disp(arena: &mut Arena, cm: &[(u32, Cir)]) -> u32 {
    let mut cur = LEAF_ID;
    for (h, c) in cm.iter().rev() {
        let pc = encode_cir_to_precir(arena, c);
        let pair = arena.fork(*h, pc);
        cur = arena.fork(pair, cur);
    }
    cur
}

// ─── 6. Module Scope, Elaborator & Multi-File Compiler ───────────────────────

#[derive(Clone, Default)]
pub struct CompiledModule {
    pub exports: Vec<(String, u32)>,
    pub all_bindings: Vec<(String, u32)>,
    pub core_map: Vec<(u32, Cir)>,
    pub export_cirs: Vec<(String, Cir)>,
    pub rec_meta: FxHashMap<String, Vec<(String, u32)>>,
    pub tag_vals: FxHashMap<String, u32>,
    pub methods: FxHashMap<String, u32>,
    pub param_meta: FxHashMap<String, (Vec<String>, Vec<(String, u32)>)>,
    pub tests: Vec<(u32, u32)>,
}

impl CompiledModule {
    pub fn get_export(&self, name: &str) -> Option<u32> {
        self.exports.iter().rev().find(|(k, _)| k == name).map(|(_, v)| *v)
    }
    pub fn get_binding(&self, name: &str) -> Option<u32> {
        self.get_export(name)
            .or_else(|| self.all_bindings.iter().rev().find(|(k, _)| k == name).map(|(_, v)| *v))
    }
}

struct ModScope {
    bindings: FxHashMap<String, u32>,
    exports_order: Vec<(String, u32)>,
    core_map: Vec<(u32, Cir)>,
    core_seen: FxHashSet<u32>,
    export_cirs: Vec<(String, Cir)>,
    rec_meta: FxHashMap<String, Vec<(String, u32)>>,
    tag_vals: FxHashMap<String, u32>,
    methods: FxHashMap<String, u32>,
    param_meta: FxHashMap<String, (Vec<String>, Vec<(String, u32)>)>,
    tests: Vec<(u32, u32)>,
    raw_mode: bool,
    is_barrel: bool,
}

impl ModScope {
    fn new(raw_mode: bool, is_barrel: bool) -> Self {
        Self {
            bindings: FxHashMap::default(),
            exports_order: Vec::new(),
            core_map: Vec::new(),
            core_seen: FxHashSet::default(),
            export_cirs: Vec::new(),
            rec_meta: FxHashMap::default(),
            tag_vals: FxHashMap::default(),
            methods: FxHashMap::default(),
            param_meta: FxHashMap::default(),
            tests: Vec::new(),
            raw_mode,
            is_barrel,
        }
    }

    fn record_core(&mut self, h: u32, cir: Cir) {
        if self.core_seen.insert(h) {
            self.core_map.push((h, cir));
        }
    }

    fn merge_core_map(&mut self, other: &[(u32, Cir)]) {
        for (h, c) in other {
            if self.core_seen.insert(*h) {
                self.core_map.push((*h, c.clone()));
            }
        }
    }

    fn settings_lookup(&self, arena: &Arena, key: &str) -> Option<u32> {
        let mut cur = *self.bindings.get("elab_settings")?;
        while let Node::Fork(entry, rest) = arena.node(cur) {
            if let Node::Fork(k_h, v_h) = arena.node(entry) {
                if arena.decode_disp_string(k_h).as_deref() == Some(key) {
                    return Some(v_h);
                }
            }
            cur = rest;
        }
        None
    }

    fn sugar_lookup(&self, arena: &Arena, name: &str) -> Option<u32> {
        self.settings_lookup(arena, name).or_else(|| self.bindings.get(name).copied())
    }

    fn pair_accessor(&self, arena: &Arena, which: &str) -> Option<u32> {
        let raw_nm = if which == "fst" { "pair_fst" } else { "pair_snd" };
        self.settings_lookup(arena, which).or_else(|| self.bindings.get(raw_nm).copied())
    }

    fn lookup_first(&self, names: &[&str]) -> Option<u32> {
        for &n in names {
            if let Some(&h) = self.bindings.get(n) {
                return Some(h);
            }
        }
        None
    }

    fn bind(&mut self, arena: &mut Arena, name: String, val: u32, is_priv: bool) {
        if name == "tree_eq" {
            arena.tree_eq_id = val;
        } else if name == "m_advance" || name == "Machine.advance" {
            arena.recognize_machine(val);
        }
        if let Some((_, short)) = name.rsplit_once('.') {
            self.methods.insert(short.to_string(), val);
        }
        self.bindings.insert(name.clone(), val);
        if !is_priv {
            self.exports_order.push((name, val));
        }
    }

    fn splice_mod(&mut self, arena: &mut Arena, m: &CompiledModule) {
        for (k, v) in &m.exports {
            if k == "tree_eq" {
                arena.tree_eq_id = *v;
            } else if k == "m_advance" || k == "Machine.advance" {
                arena.recognize_machine(*v);
            }
            self.bindings.insert(k.clone(), *v);
            if self.is_barrel {
                self.exports_order.push((k.clone(), *v));
            }
        }
        for (k, v) in &m.rec_meta {
            self.rec_meta.insert(k.clone(), v.clone());
        }
        for (k, v) in &m.tag_vals {
            self.tag_vals.insert(k.clone(), *v);
        }
        for (k, v) in &m.methods {
            self.methods.insert(k.clone(), *v);
        }
        for (k, v) in &m.param_meta {
            self.param_meta.insert(k.clone(), v.clone());
        }
        self.merge_core_map(&m.core_map);
    }
}

fn is_zero_or_nil_e(e: &Expr) -> bool {
    matches!(e, Expr::Num(0) | Expr::Leaf) || matches!(e, Expr::List(xs) if xs.is_empty())
}

fn is_one_e(e: &Expr) -> bool {
    matches!(e, Expr::Num(1))
}

fn app_head(mut e: &Expr) -> &Expr {
    while let Expr::App(f, _) = e {
        e = f;
    }
    e
}

fn is_type_like(e: &Expr) -> bool {
    match e {
        Expr::SumType(_) | Expr::RecType(_) | Expr::Arrow(_, _) | Expr::Pi { .. } => true,
        _ => match app_head(e) {
            Expr::Var(s) => s.as_bytes().first().is_some_and(|b| b.is_ascii_uppercase()),
            _ => false,
        },
    }
}

fn expr_dotted_name(e: &Expr) -> Option<String> {
    match e {
        Expr::Var(s) => Some(s.clone()),
        Expr::Field(r, f) => Some(format!("{}.{f}", expr_dotted_name(r)?)),
        _ => None,
    }
}

fn cir_head_lit(mut c: &Cir) -> Option<u32> {
    while let Cir::App(f, _) = c {
        c = f;
    }
    match c {
        Cir::Lit(h) => Some(*h),
        _ => None,
    }
}

fn is_schema_side(arena: &Arena, scope: &ModScope, merge_v: u32, c: &Cir, orig: &Expr) -> bool {
    if matches!(orig, Expr::SumType(_)) {
        return true;
    }
    if let Expr::Lam(_, b) = orig {
        if matches!(**b, Expr::SumType(_)) {
            return true;
        }
    }
    if let Cir::Lit(h) = c {
        if let Node::Stem(inner) = arena.node(*h) {
            if let Node::Fork(tag, _) = arena.node(inner) {
                if let Some(s) = arena.decode_disp_string(tag) {
                    if matches!(s.as_str(), "RawSumSchema" | "TaggedSumSchema" | "EnumSchema") {
                        return true;
                    }
                }
            }
        }
    }
    if matches!(c, Cir::App(..)) {
        if let Some(hl) = cir_head_lit(c) {
            if hl == merge_v
                || scope.bindings.get("Enum.prefix").copied() == Some(hl)
                || scope.bindings.get("Enum.merge").copied() == Some(hl)
            {
                return true;
            }
        }
    }
    false
}

fn encode_type_desc(arena: &mut Arena, e: &Expr) -> u32 {
    match e {
        Expr::Var(s) => arena.encode_disp_string(s),
        Expr::App(f, x) => {
            let tag = arena.encode_disp_string("TApp");
            let a = encode_type_desc(arena, f);
            let b = encode_type_desc(arena, x);
            let p = arena.fork(a, b);
            arena.fork(tag, p)
        }
        Expr::Arrow(a, b) => {
            let tag = arena.encode_disp_string("TFn");
            let ta = encode_type_desc(arena, a);
            let tb = encode_type_desc(arena, b);
            let p = arena.fork(ta, tb);
            arena.fork(tag, p)
        }
        Expr::Pi { dom, cod, .. } => {
            let tag = arena.encode_disp_string("TFn");
            let ta = encode_type_desc(arena, dom);
            let tb = encode_type_desc(arena, cod);
            let p = arena.fork(ta, tb);
            arena.fork(tag, p)
        }
        _ => arena.encode_disp_string("Tree"),
    }
}

fn encode_list(arena: &mut Arena, items: &[u32]) -> u32 {
    let mut cur = LEAF_ID;
    for &it in items.iter().rev() {
        cur = arena.fork(it, cur);
    }
    cur
}

fn cir_list(elems: Vec<Cir>, tail_c: Cir) -> Cir {
    let mut cur = tail_c;
    for el in elems.into_iter().rev() {
        cur = Cir::App(Box::new(Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(el))), Box::new(cur));
    }
    cur
}

fn cir_fork(a: Cir, b: Cir) -> Cir {
    Cir::App(Box::new(Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(a))), Box::new(b))
}

fn cir_stem(c: Cir) -> Cir {
    Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(c))
}

fn elab_expr_cir(
    arena: &mut Arena,
    scope: &ModScope,
    bound: &FxHashSet<String>,
    e: &Expr,
    budget: &mut i64,
) -> Result<Cir, String> {
    match e {
        Expr::Leaf => Ok(Cir::Lit(LEAF_ID)),
        Expr::Lit(h) => Ok(Cir::Lit(*h)),
        Expr::Str(s) => Ok(Cir::Lit(arena.encode_disp_string(s))),
        Expr::TagLit { full, short } => {
            if let Some(&h) = scope.tag_vals.get(full).or_else(|| scope.tag_vals.get(short)) {
                Ok(Cir::Lit(h))
            } else {
                Ok(Cir::Lit(arena.encode_disp_string(short)))
            }
        }
        Expr::Num(n) => {
            let z = scope.sugar_lookup(arena, "zero").ok_or("numeric literal requires zero in scope")?;
            let sc = scope.sugar_lookup(arena, "succ").ok_or("numeric literal requires succ in scope")?;
            let mut v = z;
            for _ in 0..*n {
                v = arena.reduce(sc, v, budget).map_err(|_| "num succ budget/loop")?;
            }
            Ok(Cir::Lit(v))
        }
        Expr::Var(nm) => {
            if bound.contains(nm) {
                Ok(Cir::Var(nm.clone()))
            } else if let Some(&h) = scope.bindings.get(nm) {
                Ok(Cir::Lit(h))
            } else {
                Ok(Cir::Var(nm.clone()))
            }
        }
        Expr::Sugar(nm) => {
            let h = scope
                .sugar_lookup(arena, nm)
                .ok_or_else(|| format!("stage0: sugar target not in scope: {nm}"))?;
            Ok(Cir::Lit(h))
        }
        Expr::App(f, x) => {
            if let Expr::App(head, _) = f.as_ref() {
                if matches!(head.as_ref(), Expr::Var(name) if name == "as") && !bound.contains("as") {
                    let identity = cir_to_tree(arena, &Cir::I, budget)?;
                    let erased = arena.fork(LEAF_ID, identity);
                    if scope.bindings.get("as") == Some(&erased) {
                        return elab_expr_cir(arena, scope, bound, x, budget);
                    }
                }
            }
            if let Expr::Record(supplied) = x.as_ref() {
                if let Some(fn_nm) = expr_dotted_name(f) {
                    if let Some((pnames, defaults)) = scope.param_meta.get(&fn_nm) {
                        let mut resolved = Vec::with_capacity(pnames.len());
                        let mut ok = true;
                        for pn in pnames {
                            if let Some((_, ve)) = supplied.iter().find(|(k, _)| k == pn) {
                                resolved.push(ve.clone());
                            } else if let Some((_, dv)) = defaults.iter().find(|(k, _)| k == pn) {
                                resolved.push(Expr::Lit(*dv));
                            } else {
                                ok = false;
                                break;
                            }
                        }
                        if ok {
                            let app_e = wrap_apps((**f).clone(), resolved);
                            return elab_expr_cir(arena, scope, bound, &app_e, budget);
                        }
                    }
                }
            }
            let fc = elab_expr_cir(arena, scope, bound, f, budget)?;
            let xc = elab_expr_cir(arena, scope, bound, x, budget)?;
            Ok(Cir::App(Box::new(fc), Box::new(xc)))
        }
        Expr::Lam(nm, b) => {
            let mut b1 = bound.clone();
            b1.insert(nm.clone());
            let bc = elab_expr_cir(arena, scope, &b1, b, budget)?;
            Ok(Cir::Lam(nm.clone(), Box::new(bc)))
        }
        Expr::Pipe(x, f) => {
            let app = Expr::App(f.clone(), x.clone());
            elab_expr_cir(arena, scope, bound, &app, budget)
        }
        Expr::Let(nm, v, b) => {
            let app = Expr::App(Box::new(Expr::Lam(nm.clone(), b.clone())), v.clone());
            elab_expr_cir(arena, scope, bound, &app, budget)
        }
        Expr::Try(inner) => {
            let tb = Expr::TryBind("__try_v".into(), inner.clone(), Box::new(Expr::Var("__try_v".into())));
            elab_expr_cir(arena, scope, bound, &tb, budget)
        }
        Expr::TryBind(nm, val, body) => {
            let rvar = Expr::Var("__try_r".into());
            let is_ok = Expr::BinOp(
                "==".into(),
                Box::new(Expr::Field(Box::new(rvar.clone()), "fst".into())),
                Box::new(Expr::Str("Ok".into())),
            );
            let ok_body = Expr::Let(nm.clone(), Box::new(Expr::Field(Box::new(rvar.clone()), "snd".into())), body.clone());
            let whole = Expr::Let(
                "__try_r".into(),
                val.clone(),
                Box::new(Expr::If(Box::new(is_ok), Box::new(ok_body), Box::new(rvar))),
            );
            elab_expr_cir(arena, scope, bound, &whole, budget)
        }
        Expr::TryIf(c, th, el) => {
            let whole = Expr::If(c.clone(), th.clone(), el.clone());
            elab_expr_cir(arena, scope, bound, &whole, budget)
        }
        Expr::LetPair(a, b, v, body) => {
            let pv = Expr::Var("__pair_tmp".into());
            let av = Expr::Field(Box::new(pv.clone()), "fst".into());
            let bv = Expr::Field(Box::new(pv), "snd".into());
            let after_b = if b == "_" {
                (**body).clone()
            } else {
                Expr::Let(b.clone(), Box::new(bv), body.clone())
            };
            let inner = if a == "_" {
                after_b
            } else {
                Expr::Let(a.clone(), Box::new(av), Box::new(after_b))
            };
            let whole = Expr::Let("__pair_tmp".into(), v.clone(), Box::new(inner));
            elab_expr_cir(arena, scope, bound, &whole, budget)
        }
        Expr::List(es) => {
            let mut cs = Vec::with_capacity(es.len());
            for el in es {
                cs.push(elab_expr_cir(arena, scope, bound, el, budget)?);
            }
            Ok(cir_list(cs, Cir::Lit(LEAF_ID)))
        }
        Expr::ListSpread(es, tl) => {
            let mut cs = Vec::with_capacity(es.len());
            for el in es {
                cs.push(elab_expr_cir(arena, scope, bound, el, budget)?);
            }
            let tc = elab_expr_cir(arena, scope, bound, tl, budget)?;
            Ok(cir_list(cs, tc))
        }
        Expr::If(c, th, el) => {
            let cond_h = scope.sugar_lookup(arena, "cond").ok_or("if requires cond in scope")?;
            let cc = elab_expr_cir(arena, scope, bound, c, budget)?;
            let tc = elab_expr_cir(arena, scope, bound, th, budget)?;
            let ec = elab_expr_cir(arena, scope, bound, el, budget)?;
            let mut fvs = Vec::new();
            let mut seen = FxHashSet::default();
            cir_collect_free_vars(&tc, &FxHashSet::default(), &mut fvs, &mut seen);
            cir_collect_free_vars(&ec, &FxHashSet::default(), &mut fvs, &mut seen);
            let mut th_fn = tc;
            let mut el_fn = ec;
            for fv in fvs.iter().rev() {
                th_fn = Cir::Lam(fv.clone(), Box::new(th_fn));
                el_fn = Cir::Lam(fv.clone(), Box::new(el_fn));
            }
            let mut sel = Cir::App(
                Box::new(Cir::App(
                    Box::new(Cir::App(Box::new(Cir::Lit(cond_h)), Box::new(cc))),
                    Box::new(th_fn),
                )),
                Box::new(el_fn),
            );
            for fv in fvs {
                sel = Cir::App(Box::new(sel), Box::new(Cir::Var(fv)));
            }
            Ok(sel)
        }
        Expr::BinOp(op, a, b) => match op.as_str() {
            "=" => {
                let e2 = Expr::App(
                    Box::new(Expr::App(Box::new(Expr::Sugar("Eq".into())), a.clone())),
                    b.clone(),
                );
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "<->" => {
                let e2 = Expr::App(
                    Box::new(Expr::App(Box::new(Expr::Sugar("Path".into())), a.clone())),
                    b.clone(),
                );
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "==" => {
                if let Some(lh) = scope.sugar_lookup(arena, "is_leaf") {
                    if is_zero_or_nil_e(b) {
                        let ac = elab_expr_cir(arena, scope, bound, a, budget)?;
                        return Ok(Cir::App(Box::new(Cir::Lit(lh)), Box::new(ac)));
                    }
                    if is_zero_or_nil_e(a) {
                        let bc = elab_expr_cir(arena, scope, bound, b, budget)?;
                        return Ok(Cir::App(Box::new(Cir::Lit(lh)), Box::new(bc)));
                    }
                }
                let e2 = Expr::App(
                    Box::new(Expr::App(Box::new(Expr::Sugar("tree_eq".into())), a.clone())),
                    b.clone(),
                );
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "!=" => {
                let eq = Expr::BinOp("==".into(), a.clone(), b.clone());
                let e2 = Expr::If(
                    Box::new(eq),
                    Box::new(Expr::Var("false".into())),
                    Box::new(Expr::Var("true".into())),
                );
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "&&" => {
                let e2 = Expr::If(a.clone(), b.clone(), Box::new(Expr::Var("false".into())));
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "||" => {
                let e2 = Expr::If(a.clone(), Box::new(Expr::Var("true".into())), b.clone());
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "+" => {
                let mh = scope
                    .sugar_lookup(arena, "enum_merge")
                    .or_else(|| scope.bindings.get("Enum.merge").copied());
                let val_add: Option<Expr> = if is_type_like(a) || is_type_like(b) {
                    None
                } else if let Some(sc) = scope.sugar_lookup(arena, "succ") {
                    if is_one_e(b) {
                        Some(Expr::App(Box::new(Expr::Lit(sc)), a.clone()))
                    } else if is_one_e(a) {
                        Some(Expr::App(Box::new(Expr::Lit(sc)), b.clone()))
                    } else {
                        scope.lookup_first(&["Nat.add", "raw_nat_add"]).map(|afn| {
                            Expr::App(Box::new(Expr::App(Box::new(Expr::Lit(afn)), a.clone())), b.clone())
                        })
                    }
                } else {
                    scope.lookup_first(&["Nat.add", "raw_nat_add"]).map(|afn| {
                        Expr::App(Box::new(Expr::App(Box::new(Expr::Lit(afn)), a.clone())), b.clone())
                    })
                };
                if let Some(mv) = mh {
                    let ac = elab_expr_cir(arena, scope, bound, a, budget)?;
                    let bc = elab_expr_cir(arena, scope, bound, b, budget)?;
                    let a_sc = is_schema_side(arena, scope, mv, &ac, a);
                    let b_sc = is_schema_side(arena, scope, mv, &bc, b);
                    if a_sc && b_sc {
                        return Ok(Cir::App(
                            Box::new(Cir::App(Box::new(Cir::Lit(mv)), Box::new(ac))),
                            Box::new(bc),
                        ));
                    }
                    if a_sc || b_sc {
                        return Err("cannot combine schema with non-schema using '+'".into());
                    }
                    if let Some(ve) = val_add {
                        return elab_expr_cir(arena, scope, bound, &ve, budget);
                    }
                    let eh = scope.sugar_lookup(arena, "Either").ok_or("sugar target not in scope: Either")?;
                    Ok(Cir::App(Box::new(Cir::App(Box::new(Cir::Lit(eh)), Box::new(ac))), Box::new(bc)))
                } else if let Some(ve) = val_add {
                    elab_expr_cir(arena, scope, bound, &ve, budget)
                } else {
                    let e2 = Expr::App(
                        Box::new(Expr::App(Box::new(Expr::Sugar("Either".into())), a.clone())),
                        b.clone(),
                    );
                    elab_expr_cir(arena, scope, bound, &e2, budget)
                }
            }
            "*" => {
                if !is_type_like(a) && !is_type_like(b) {
                    if let Some(mfn) = scope.lookup_first(&["Nat.mul", "raw_nat_mul"]) {
                        let e2 = Expr::App(Box::new(Expr::App(Box::new(Expr::Lit(mfn)), a.clone())), b.clone());
                        return elab_expr_cir(arena, scope, bound, &e2, budget);
                    }
                }
                let e2 = Expr::App(
                    Box::new(Expr::App(Box::new(Expr::Sugar("Pair".into())), a.clone())),
                    b.clone(),
                );
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "-" => {
                if is_one_e(b) {
                    if let Some(pfn) = scope.lookup_first(&["nat_pred", "Nat.pred"]) {
                        let e2 = Expr::App(Box::new(Expr::Lit(pfn)), a.clone());
                        return elab_expr_cir(arena, scope, bound, &e2, budget);
                    }
                }
                let sfn = scope
                    .lookup_first(&["Nat.sub", "Nat.saturating_sub", "raw_nat_sub"])
                    .ok_or("'-' requires Nat.sub or raw_nat_sub in scope")?;
                let e2 = Expr::App(Box::new(Expr::App(Box::new(Expr::Lit(sfn)), a.clone())), b.clone());
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "<" | "<=" | ">" | ">=" => {
                let is_lt = op == "<" || op == ">";
                let flip = op == ">" || op == ">=";
                let (lc, rc) = if flip { (b, a) } else { (a, b) };
                let cfn = scope
                    .lookup_first(if is_lt { &["nat_lt", "Nat.lt"] } else { &["nat_le", "Nat.le"] })
                    .ok_or("comparison requires nat_lt/nat_le in scope")?;
                let e2 = Expr::App(Box::new(Expr::App(Box::new(Expr::Lit(cfn)), lc.clone())), rc.clone());
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            "++" => {
                let afn = scope
                    .lookup_first(&["raw_append", "append", "List.append"])
                    .ok_or("'++' requires raw_append or append in scope")?;
                let e2 = Expr::App(Box::new(Expr::App(Box::new(Expr::Lit(afn)), a.clone())), b.clone());
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
            other => {
                let e2 = Expr::App(
                    Box::new(Expr::App(Box::new(Expr::Var(other.into())), a.clone())),
                    b.clone(),
                );
                elab_expr_cir(arena, scope, bound, &e2, budget)
            }
        },
        Expr::Field(recv, fld) => {
            if fld == "fst" || fld == "snd" {
                let acc = scope.pair_accessor(arena, fld).ok_or("pair accessor not in scope")?;
                let rc = elab_expr_cir(arena, scope, bound, recv, budget)?;
                return Ok(Cir::App(Box::new(Cir::Lit(acc)), Box::new(rc)));
            }
            if let Expr::Var(rv) = recv.as_ref() {
                let full = format!("{rv}.{fld}");
                if bound.contains(&full) {
                    return Ok(Cir::Var(full));
                }
                if !bound.contains(rv) {
                    if let Some(&h) = scope.bindings.get(&full) {
                        return Ok(Cir::Lit(h));
                    }
                    if let Some(rm) = scope.rec_meta.get(rv) {
                        if let Some((_, h)) = rm.iter().rev().find(|(k, _)| k == fld) {
                            return Ok(Cir::Lit(*h));
                        }
                    }
                }
            } else if let Some(dotted) = expr_dotted_name(recv) {
                let full = format!("{dotted}.{fld}");
                if let Some((rv, rest)) = dotted.split_once('.') {
                    if !bound.contains(rv) {
                        if let Some(&h) = scope.bindings.get(&full) {
                            return Ok(Cir::Lit(h));
                        }
                        let q = format!("{rest}.{fld}");
                        if let Some(rm) = scope.rec_meta.get(rv) {
                            if let Some((_, h)) = rm.iter().rev().find(|(k, _)| k == &q) {
                                return Ok(Cir::Lit(*h));
                            }
                        }
                    }
                }
            }
            if let Some(&h) = scope.bindings.get(fld) {
                let rc = elab_expr_cir(arena, scope, bound, recv, budget)?;
                return Ok(Cir::App(Box::new(Cir::Lit(h)), Box::new(rc)));
            }
            if let Some(&h) = scope.methods.get(fld) {
                let rc = elab_expr_cir(arena, scope, bound, recv, budget)?;
                return Ok(Cir::App(Box::new(Cir::Lit(h)), Box::new(rc)));
            }
            let e2 = Expr::App(Box::new(Expr::Var(fld.clone())), recv.clone());
            elab_expr_cir(arena, scope, bound, &e2, budget)
        }
        Expr::RecordUpdate(base, fs) => {
            let mut cur = base.as_ref().clone();
            for (k, v) in fs {
                let kv = Expr::App(
                    Box::new(Expr::App(
                        Box::new(Expr::Sugar("pair".into())),
                        Box::new(Expr::Str(k.clone())),
                    )),
                    Box::new(v.clone()),
                );
                cur = Expr::App(
                    Box::new(Expr::App(Box::new(Expr::Sugar("pair".into())), Box::new(kv))),
                    Box::new(cur),
                );
            }
            elab_expr_cir(arena, scope, bound, &cur, budget)
        }
        Expr::Record(fs) => {
            let mk = scope.sugar_lookup(arena, "make_record").ok_or("record literal requires make_record")?;
            let lc = scope.sugar_lookup(arena, "list_const").ok_or("record literal requires list_const")?;
            let mut val_cs = Vec::with_capacity(fs.len());
            let mut name_hs = Vec::with_capacity(fs.len());
            for (k, v) in fs {
                name_hs.push(arena.encode_disp_string(k));
                let vc = elab_expr_cir(arena, scope, bound, v, budget)?;
                val_cs.push(Cir::App(Box::new(Cir::Lit(lc)), Box::new(vc)));
            }
            let names_h = encode_list(arena, &name_hs);
            Ok(Cir::App(
                Box::new(Cir::App(Box::new(Cir::Lit(mk)), Box::new(Cir::Lit(names_h)))),
                Box::new(cir_list(val_cs, Cir::Lit(LEAF_ID))),
            ))
        }
        Expr::Pi { name, dom, cod, .. } => {
            let e2 = Expr::App(
                Box::new(Expr::App(Box::new(Expr::Sugar("Pi".into())), dom.clone())),
                Box::new(Expr::Lam(name.clone(), cod.clone())),
            );
            elab_expr_cir(arena, scope, bound, &e2, budget)
        }
        Expr::Arrow(dom, cod) => {
            let e2 = Expr::Pi { name: "_".into(), dom: dom.clone(), cod: cod.clone(), is_end: true };
            elab_expr_cir(arena, scope, bound, &e2, budget)
        }
        Expr::Rec(nm, body) => {
            let e2 = Expr::App(
                Box::new(Expr::Var("fix".into())),
                Box::new(Expr::Lam(nm.clone(), body.clone())),
            );
            elab_expr_cir(arena, scope, bound, &e2, budget)
        }
        Expr::SumType(vs) => {
            let tag_hit = scope.sugar_lookup(arena, "enum_tag");
            let checked = if !scope.raw_mode {
                match (
                    scope.sugar_lookup(arena, "ADT"),
                    scope.sugar_lookup(arena, "Implicit"),
                    scope.sugar_lookup(arena, "Pi"),
                    scope.sugar_lookup(arena, "Bool"),
                ) {
                    (Some(adt), Some(imp), Some(pi), Some(bl)) => Some((adt, imp, pi, bl)),
                    _ => None,
                }
            } else {
                None
            };
            if let Some((adt, imp, pi, bl)) = checked {
                let mut cur = Cir::Lit(LEAF_ID);
                for (vhd, args) in vs.iter().rev() {
                    let hd_c = match vhd {
                        SumVarHead::Plain(nm) => Cir::Lit(arena.encode_disp_string(nm)),
                        SumVarHead::Named(nm, fnms) => {
                            let tag = arena.encode_disp_string("Named");
                            let nh = arena.encode_disp_string(nm);
                            let fhs: Vec<u32> = fnms.iter().map(|s| arena.encode_disp_string(s)).collect();
                            let fl = encode_list(arena, &fhs);
                            let p = arena.fork(nh, fl);
                            Cir::Lit(arena.fork(tag, p))
                        }
                        SumVarHead::EffOp { name, field_names, ret_ty } => {
                            let ret_c = elab_expr_cir(arena, scope, bound, ret_ty, budget)?;
                            let tag = Cir::Lit(arena.encode_disp_string("EffOp"));
                            let nh = Cir::Lit(arena.encode_disp_string(name));
                            let fhs: Vec<u32> = field_names.iter().map(|s| arena.encode_disp_string(s)).collect();
                            let fl = Cir::Lit(encode_list(arena, &fhs));
                            cir_fork(tag, cir_fork(nh, cir_fork(fl, ret_c)))
                        }
                    };
                    let mut arg_cs = Vec::with_capacity(args.len());
                    for a in args {
                        arg_cs.push(elab_expr_cir(arena, scope, bound, a, budget)?);
                    }
                    cur = cir_fork(cir_fork(hd_c, cir_list(arg_cs, Cir::Lit(LEAF_ID))), cur);
                }
                let payload = cir_fork(
                    Cir::Lit(adt),
                    cir_fork(Cir::Lit(imp), cir_fork(Cir::Lit(pi), cir_fork(Cir::Lit(bl), cur))),
                );
                let sc_tag = Cir::Lit(arena.encode_disp_string("CheckedSumSchema"));
                let sc = cir_stem(cir_fork(sc_tag, payload));
                if let Some(tv) = tag_hit {
                    let tt = Cir::Lit(arena.encode_disp_string("TaggedSumSchema"));
                    Ok(cir_stem(cir_fork(tt, cir_fork(Cir::Lit(tv), sc))))
                } else {
                    Ok(sc)
                }
            } else {
                let mut v_hs = Vec::with_capacity(vs.len());
                for (vhd, args) in vs {
                    let hdr = match vhd {
                        SumVarHead::Plain(nm) => arena.encode_disp_string(nm),
                        SumVarHead::Named(nm, fnms) => {
                            let tag = arena.encode_disp_string("Named");
                            let nh = arena.encode_disp_string(nm);
                            let fhs: Vec<u32> = fnms.iter().map(|s| arena.encode_disp_string(s)).collect();
                            let fl = encode_list(arena, &fhs);
                            let p = arena.fork(nh, fl);
                            arena.fork(tag, p)
                        }
                        SumVarHead::EffOp { name, field_names, ret_ty } => {
                            let tag = arena.encode_disp_string("EffOp");
                            let nh = arena.encode_disp_string(name);
                            let fhs: Vec<u32> = field_names.iter().map(|s| arena.encode_disp_string(s)).collect();
                            let fl = encode_list(arena, &fhs);
                            let rt = encode_type_desc(arena, ret_ty);
                            let p2 = arena.fork(fl, rt);
                            let p1 = arena.fork(nh, p2);
                            arena.fork(tag, p1)
                        }
                    };
                    let dhs: Vec<u32> = args.iter().map(|a| encode_type_desc(arena, a)).collect();
                    let dl = encode_list(arena, &dhs);
                    v_hs.push(arena.fork(hdr, dl));
                }
                let vl = encode_list(arena, &v_hs);
                let rtag = arena.encode_disp_string("RawSumSchema");
                let rf = arena.fork(rtag, vl);
                let schema = arena.stem(rf);
                if let Some(tv) = tag_hit {
                    let ttag = arena.encode_disp_string("TaggedSumSchema");
                    let tp = arena.fork(tv, schema);
                    let tf = arena.fork(ttag, tp);
                    Ok(Cir::Lit(arena.stem(tf)))
                } else {
                    Ok(Cir::Lit(schema))
                }
            }
        }
        Expr::RecType(fs) => {
            let mut f_hs = Vec::with_capacity(fs.len());
            for f in fs {
                let nh = arena.encode_disp_string(&f.name);
                let dh = match &f.ty {
                    Some(te) => encode_type_desc(arena, te),
                    None => arena.encode_disp_string("Tree"),
                };
                f_hs.push(arena.fork(nh, dh));
            }
            let fl = encode_list(arena, &f_hs);
            let rtag = arena.encode_disp_string("RawRecSchema");
            let rf = arena.fork(rtag, fl);
            Ok(Cir::Lit(arena.stem(rf)))
        }
        // Stage zero only emits runtime trees. The checked frontend records proof hints.
        Expr::Ann(x, _) => elab_expr_cir(arena, scope, bound, x, budget),
        Expr::Match(scrut, arms) => elab_match_cir(arena, scope, bound, scrut, arms, budget),
        other => Err(format!("stage0: unsupported expression form: {other:?}")),
    }
}

fn fresh_for(base: &str, body: &Cir) -> String {
    let mut n = base.to_string();
    while cir_contains_free(body, &n) {
        n.push('_');
    }
    n
}

fn mk_lazy_if(cond_h: u32, c_cir: Cir, t_cir: Cir, e_cir: Cir) -> Cir {
    let mut fvs = Vec::new();
    let mut seen = FxHashSet::default();
    cir_collect_free_vars(&t_cir, &FxHashSet::default(), &mut fvs, &mut seen);
    cir_collect_free_vars(&e_cir, &FxHashSet::default(), &mut fvs, &mut seen);
    let mut th_fn = t_cir;
    let mut el_fn = e_cir;
    for fv in fvs.iter().rev() {
        th_fn = Cir::Lam(fv.clone(), Box::new(th_fn));
        el_fn = Cir::Lam(fv.clone(), Box::new(el_fn));
    }
    let mut out = Cir::App(
        Box::new(Cir::App(
            Box::new(Cir::App(Box::new(Cir::Lit(cond_h)), Box::new(c_cir))),
            Box::new(th_fn),
        )),
        Box::new(el_fn),
    );
    for fv in fvs {
        out = Cir::App(Box::new(out), Box::new(Cir::Var(fv)));
    }
    out
}

fn count_top_uses(c: &Cir, target: &str, under_lam: bool) -> (usize, bool) {
    match c {
        Cir::Lit(_) | Cir::S | Cir::K | Cir::I => (0, false),
        Cir::Var(v) => if v == target { (1, under_lam) } else { (0, false) },
        Cir::App(f, x) => {
            let (c1, u1) = count_top_uses(f, target, under_lam);
            let (c2, u2) = count_top_uses(x, target, under_lam);
            (c1 + c2, u1 || u2)
        }
        Cir::Lam(x, b) => {
            if x == target {
                (0, false)
            } else {
                count_top_uses(b, target, true)
            }
        }
    }
}

fn subst_top(c: Cir, subs: &FxHashMap<String, Cir>) -> Cir {
    if subs.is_empty() {
        return c;
    }
    match c {
        Cir::Lit(_) | Cir::Lam(..) | Cir::S | Cir::K | Cir::I => c,
        Cir::Var(ref v) => subs.get(v).cloned().unwrap_or(c),
        Cir::App(f, x) => Cir::App(Box::new(subst_top(*f, subs)), Box::new(subst_top(*x, subs))),
    }
}

fn slot_names_flat(slots: &[Slot]) -> Vec<String> {
    let mut out = Vec::new();
    for s in slots {
        match s {
            Slot::Name(n) => out.push(n.clone()),
            Slot::Tup(sub) => out.extend(slot_names_flat(sub)),
        }
    }
    out
}

fn elab_match_cir(
    arena: &mut Arena,
    scope: &ModScope,
    bound: &FxHashSet<String>,
    scrut: &Expr,
    raw_arms: &[(Pat, Expr)],
    budget: &mut i64,
) -> Result<Cir, String> {
    let cond_cir = elab_expr_cir(arena, scope, bound, scrut, budget)?;
    let cond_h = scope.sugar_lookup(arena, "cond").ok_or("match requires cond in scope")?;
    let is_leaf_h = scope.sugar_lookup(arena, "is_leaf");
    let is_stem_h = scope.sugar_lookup(arena, "is_stem");
    let is_fork_h = scope.sugar_lookup(arena, "is_fork");
    let stem_child_h = scope.sugar_lookup(arena, "stem_child");
    let pair_fst_h = scope.sugar_lookup(arena, "pair_fst");
    let pair_snd_h = scope.sugar_lookup(arena, "pair_snd");

    let is_wildcard = |p: &Pat| matches!(&p.kind, PatKind::Ctor { short, .. } if short == "_");
    let is_rich_pat = |p: &Pat| {
        matches!(p.kind, PatKind::LitNum(_) | PatKind::LitStr(_) | PatKind::ListNil | PatKind::ListCons(_))
            || matches!(&p.kind, PatKind::Ctor { full, short } if full == "succ" && short == "succ" && p.binders.as_ref().is_some_and(|b| !b.is_empty()))
    };
    let has_rich = raw_arms.iter().any(|(p, _)| !is_wildcard(p) && is_rich_pat(p));
    let named_raw: Vec<&(Pat, Expr)> = raw_arms.iter().filter(|(p, _)| !is_wildcard(p)).collect();
    let is_tree_match = !has_rich
        && !named_raw.is_empty()
        && named_raw.iter().all(|(p, _)| match &p.kind {
            PatKind::Ctor { full, short } => {
                full == short
                    && matches!(short.as_str(), "Leaf" | "Stem" | "Fork")
                    && !scope.tag_vals.contains_key(short)
            }
            _ => false,
        })
        && is_leaf_h.is_some()
        && is_stem_h.is_some()
        && is_fork_h.is_some()
        && stem_child_h.is_some()
        && pair_fst_h.is_some()
        && pair_snd_h.is_some();

    struct ElabArm {
        pat: Pat,
        binders: Vec<String>,
        body_cir: Cir,
    }
    let mut arms = Vec::with_capacity(raw_arms.len());
    for (pat, body) in raw_arms {
        let mut b1 = bound.clone();
        let has_nested_tup = pat
            .binders
            .as_ref()
            .is_some_and(|bs| bs.iter().any(|s| matches!(s, Slot::Tup(_))));
        let (binders, body_cir) = if has_nested_tup {
            let bs = pat.binders.as_ref().unwrap();
            let mut flat_names: Vec<String> = Vec::with_capacity(bs.len());
            let mut destructs: Vec<(String, &[Slot])> = Vec::new();
            for (k, sl) in bs.iter().enumerate() {
                match sl {
                    Slot::Name(n) => flat_names.push(n.clone()),
                    Slot::Tup(sub) => {
                        let tmp = format!("__pb_{k}");
                        flat_names.push(tmp.clone());
                        destructs.push((tmp, sub.as_slice()));
                    }
                }
            }
            let mut lets = Vec::new();
            for (tmp, sub) in destructs {
                emit_pair_bindings(sub, Expr::Var(tmp.clone()), &mut lets, &tmp);
            }
            let mut wrapped = body.clone();
            for (nm, val) in lets.into_iter().rev() {
                wrapped = Expr::Let(nm, Box::new(val), Box::new(wrapped));
            }
            for n in &flat_names {
                if n != "_" {
                    b1.insert(n.clone());
                }
            }
            let bc = elab_expr_cir(arena, scope, &b1, &wrapped, budget)?;
            (flat_names, bc)
        } else {
            let bs = pat.binders.as_deref().map(slot_names_flat).unwrap_or_default();
            for n in &bs {
                if n != "_" {
                    b1.insert(n.clone());
                }
            }
            let bc = elab_expr_cir(arena, scope, &b1, body, budget)?;
            (bs, bc)
        };
        arms.push(ElabArm { pat: pat.clone(), binders, body_cir });
    }

    let named: Vec<&ElabArm> = arms.iter().filter(|a| !is_wildcard(&a.pat)).collect();
    let wildcard: Option<&ElabArm> = arms.iter().find(|a| is_wildcard(&a.pat));

    let all_bodies_dummy = arms.iter().fold(Cir::Lit(LEAF_ID), |acc, a| {
        Cir::App(Box::new(acc), Box::new(a.body_cir.clone()))
    });
    let (wrap_scrut, s_var) = match &cond_cir {
        Cir::Var(v) => (false, v.clone()),
        _ => (true, fresh_for("__ms", &all_bodies_dummy)),
    };
    let s_expr = Cir::Var(s_var.clone());

    if named.is_empty() {
        let res = wildcard.map(|w| w.body_cir.clone()).unwrap_or(Cir::Lit(LEAF_ID));
        return Ok(if wrap_scrut {
            Cir::App(Box::new(Cir::Lam(s_var, Box::new(res))), Box::new(cond_cir))
        } else {
            res
        });
    }

    if is_tree_match {
        let il = is_leaf_h.unwrap();
        let is = is_stem_h.unwrap();
        let ifk = is_fork_h.unwrap();
        let sc = stem_child_h.unwrap();
        let pf = pair_fst_h.unwrap();
        let ps = pair_snd_h.unwrap();
        let tree_arm_body = |a: &ElabArm| -> Cir {
            match &a.pat.kind {
                PatKind::Ctor { short, .. } if short == "Leaf" || short == "_" => a.body_cir.clone(),
                PatKind::Ctor { short, .. } if short == "Stem" => {
                    let b = a.binders.first().map(String::as_str).unwrap_or("_");
                    if b == "_" {
                        a.body_cir.clone()
                    } else {
                        Cir::App(
                            Box::new(Cir::Lam(b.to_string(), Box::new(a.body_cir.clone()))),
                            Box::new(Cir::App(Box::new(Cir::Lit(sc)), Box::new(s_expr.clone()))),
                        )
                    }
                }
                _ => {
                    let b0 = a.binders.first().map(String::as_str);
                    let b1 = a.binders.get(1).map(String::as_str);
                    let has0 = b0.is_some_and(|b| b != "_");
                    let has1 = b1.is_some_and(|b| b != "_");
                    let mut res = a.body_cir.clone();
                    if has1 {
                        res = Cir::Lam(b1.unwrap().to_string(), Box::new(res));
                    }
                    if has0 {
                        res = Cir::Lam(b0.unwrap().to_string(), Box::new(res));
                    }
                    if has0 {
                        res = Cir::App(
                            Box::new(res),
                            Box::new(Cir::App(Box::new(Cir::Lit(pf)), Box::new(s_expr.clone()))),
                        );
                    }
                    if has1 {
                        res = Cir::App(
                            Box::new(res),
                            Box::new(Cir::App(Box::new(Cir::Lit(ps)), Box::new(s_expr.clone()))),
                        );
                    }
                    res
                }
            }
        };
        let tree_test = |a: &ElabArm| -> Cir {
            let pred = match &a.pat.kind {
                PatKind::Ctor { short, .. } if short == "Leaf" => il,
                PatKind::Ctor { short, .. } if short == "Stem" => is,
                _ => ifk,
            };
            Cir::App(Box::new(Cir::Lit(pred)), Box::new(s_expr.clone()))
        };
        let mut chain = if let Some(w) = wildcard {
            tree_arm_body(w)
        } else {
            tree_arm_body(named[named.len() - 1])
        };
        let start = if wildcard.is_some() { named.len() } else { named.len() - 1 };
        for k in (0..start).rev() {
            chain = mk_lazy_if(cond_h, tree_test(named[k]), tree_arm_body(named[k]), chain);
        }
        return Ok(if wrap_scrut {
            Cir::App(Box::new(Cir::Lam(s_var, Box::new(chain))), Box::new(cond_cir))
        } else {
            chain
        });
    }

    let tree_eq_h = scope.sugar_lookup(arena, "tree_eq").ok_or("match requires tree_eq")?;
    let pf = pair_fst_h.ok_or("match requires pair_fst")?;
    let ps = pair_snd_h.ok_or("match requires pair_snd")?;

    if has_rich {
        let il = is_leaf_h.ok_or("rich match requires is_leaf")?;
        let ifk = is_fork_h.ok_or("rich match requires is_fork")?;
        let false_h = scope.bindings.get("false").copied().unwrap_or_else(|| arena.stem(LEAF_ID));
        let rich_arm_body = |a: &ElabArm| -> Cir {
            match &a.pat.kind {
                PatKind::LitNum(_) | PatKind::LitStr(_) | PatKind::ListNil => a.body_cir.clone(),
                PatKind::Ctor { short, .. } if short == "_" => a.body_cir.clone(),
                PatKind::Ctor { short, .. } if short == "succ" => {
                    let b = a.binders.first().map(String::as_str).unwrap_or("_");
                    if b == "_" {
                        a.body_cir.clone()
                    } else {
                        Cir::App(
                            Box::new(Cir::Lam(b.to_string(), Box::new(a.body_cir.clone()))),
                            Box::new(Cir::App(Box::new(Cir::Lit(ps)), Box::new(s_expr.clone()))),
                        )
                    }
                }
                PatKind::ListCons(has_spread) => {
                    let m = if *has_spread { a.binders.len().saturating_sub(1) } else { a.binders.len() };
                    let mut active: Vec<(String, Cir)> = Vec::new();
                    for k in 0..m {
                        let b = &a.binders[k];
                        if b != "_" {
                            let mut cur = s_expr.clone();
                            for _ in 0..k {
                                cur = Cir::App(Box::new(Cir::Lit(ps)), Box::new(cur));
                            }
                            active.push((b.clone(), Cir::App(Box::new(Cir::Lit(pf)), Box::new(cur))));
                        }
                    }
                    if *has_spread {
                        if let Some(tb) = a.binders.get(m) {
                            if tb != "_" {
                                let mut cur = s_expr.clone();
                                for _ in 0..m {
                                    cur = Cir::App(Box::new(Cir::Lit(ps)), Box::new(cur));
                                }
                                active.push((tb.clone(), cur));
                            }
                        }
                    }
                    let mut res = a.body_cir.clone();
                    for (b, _) in active.iter().rev() {
                        res = Cir::Lam(b.clone(), Box::new(res));
                    }
                    for (_, ex) in active {
                        res = Cir::App(Box::new(res), Box::new(ex));
                    }
                    res
                }
                _ => a.body_cir.clone(),
            }
        };
        let mut rich_test = |a: &ElabArm| -> Result<Cir, String> {
            match &a.pat.kind {
                PatKind::ListNil => Ok(Cir::App(Box::new(Cir::Lit(il)), Box::new(s_expr.clone()))),
                PatKind::LitNum(0) => Ok(Cir::App(Box::new(Cir::Lit(il)), Box::new(s_expr.clone()))),
                PatKind::LitNum(n) => {
                    let nc = elab_expr_cir(arena, scope, bound, &Expr::Num(*n), budget)?;
                    Ok(Cir::App(
                        Box::new(Cir::App(Box::new(Cir::Lit(tree_eq_h)), Box::new(s_expr.clone()))),
                        Box::new(nc),
                    ))
                }
                PatKind::LitStr(st) => {
                    let sh = arena.encode_disp_string(st);
                    Ok(Cir::App(
                        Box::new(Cir::App(Box::new(Cir::Lit(tree_eq_h)), Box::new(s_expr.clone()))),
                        Box::new(Cir::Lit(sh)),
                    ))
                }
                PatKind::Ctor { short, .. } if short == "succ" => {
                    Ok(Cir::App(Box::new(Cir::Lit(ifk)), Box::new(s_expr.clone())))
                }
                PatKind::ListCons(has_spread) => {
                    let m = if *has_spread { a.binders.len().saturating_sub(1) } else { a.binders.len() };
                    let mut cond = Cir::App(Box::new(Cir::Lit(ifk)), Box::new(s_expr.clone()));
                    for k in 1..m {
                        let mut cur = s_expr.clone();
                        for _ in 0..k {
                            cur = Cir::App(Box::new(Cir::Lit(ps)), Box::new(cur));
                        }
                        cond = mk_lazy_if(
                            cond_h,
                            cond,
                            Cir::App(Box::new(Cir::Lit(ifk)), Box::new(cur)),
                            Cir::Lit(false_h),
                        );
                    }
                    if !*has_spread {
                        let mut cur = s_expr.clone();
                        for _ in 0..m {
                            cur = Cir::App(Box::new(Cir::Lit(ps)), Box::new(cur));
                        }
                        cond = mk_lazy_if(
                            cond_h,
                            cond,
                            Cir::App(Box::new(Cir::Lit(il)), Box::new(cur)),
                            Cir::Lit(false_h),
                        );
                    }
                    Ok(cond)
                }
                PatKind::Ctor { full, short } => {
                    let tv = scope
                        .tag_vals
                        .get(full)
                        .or_else(|| scope.tag_vals.get(short))
                        .copied()
                        .unwrap_or_else(|| arena.encode_disp_string(short));
                    let eq = Cir::App(
                        Box::new(Cir::App(
                            Box::new(Cir::Lit(tree_eq_h)),
                            Box::new(Cir::App(Box::new(Cir::Lit(pf)), Box::new(s_expr.clone()))),
                        )),
                        Box::new(Cir::Lit(tv)),
                    );
                    Ok(mk_lazy_if(
                        cond_h,
                        Cir::App(Box::new(Cir::Lit(ifk)), Box::new(s_expr.clone())),
                        eq,
                        Cir::Lit(false_h),
                    ))
                }
            }
        };
        let mut chain = if let Some(w) = wildcard {
            rich_arm_body(w)
        } else {
            rich_arm_body(named[named.len() - 1])
        };
        let start = if wildcard.is_some() { named.len() } else { named.len() - 1 };
        for k in (0..start).rev() {
            let t = rich_test(named[k])?;
            chain = mk_lazy_if(cond_h, t, rich_arm_body(named[k]), chain);
        }
        return Ok(if wrap_scrut {
            Cir::App(Box::new(Cir::Lam(s_var, Box::new(chain))), Box::new(cond_cir))
        } else {
            chain
        });
    }

    // Tagged variant match (lib/frontend/expr.disp).
    let variant_arm_body = |a: &ElabArm| -> Cir {
        if is_wildcard(&a.pat) {
            return a.body_cir.clone();
        }
        let active: Vec<(&str, usize)> = a
            .binders
            .iter()
            .enumerate()
            .filter(|(_, b)| b.as_str() != "_")
            .map(|(k, b)| (b.as_str(), k))
            .collect();
        if active.is_empty() {
            return a.body_cir.clone();
        }
        let payload = Cir::App(Box::new(Cir::Lit(ps)), Box::new(s_expr.clone()));
        let proj_of = |base: &Cir, k: usize| -> Cir {
            let mut cur = base.clone();
            for _ in 0..k {
                cur = Cir::App(Box::new(Cir::Lit(ps)), Box::new(cur));
            }
            if k + 1 < a.binders.len() {
                cur = Cir::App(Box::new(Cir::Lit(pf)), Box::new(cur));
            }
            cur
        };
        let p_var = fresh_for("__mp", &a.body_cir);
        let p_expr = Cir::Var(p_var.clone());
        let mut subs = FxHashMap::default();
        let mut remaining = Vec::new();
        for &(b, k) in &active {
            let (cnt, under) = count_top_uses(&a.body_cir, b, false);
            if cnt == 0 {
                continue;
            }
            if cnt == 1 && !under {
                subs.insert(b.to_string(), proj_of(&p_expr, k));
            } else {
                remaining.push((b, k));
            }
        }
        let mut body = subst_top(a.body_cir.clone(), &subs);
        if !remaining.is_empty() {
            let mut lam = body;
            for &(b, _) in remaining.iter().rev() {
                lam = Cir::Lam(b.to_string(), Box::new(lam));
            }
            let mut appd = lam;
            for &(_, k) in &remaining {
                appd = Cir::App(Box::new(appd), Box::new(proj_of(&p_expr, k)));
            }
            body = appd;
        }
        let (p_cnt, p_under) = count_top_uses(&body, &p_var, false);
        if p_cnt == 0 {
            return body;
        }
        if !p_under && (p_cnt == 1 || p_cnt <= 6) {
            let mut psub = FxHashMap::default();
            psub.insert(p_var, payload);
            return subst_top(body, &psub);
        }
        Cir::App(Box::new(Cir::Lam(p_var, Box::new(body))), Box::new(payload))
    };

    let mut tag_eq = |a: &ElabArm| -> Cir {
        let tv = match &a.pat.kind {
            PatKind::Ctor { full, short } => scope
                .tag_vals
                .get(full)
                .or_else(|| scope.tag_vals.get(short))
                .copied()
                .unwrap_or_else(|| arena.encode_disp_string(short)),
            _ => LEAF_ID,
        };
        Cir::App(
            Box::new(Cir::App(
                Box::new(Cir::Lit(tree_eq_h)),
                Box::new(Cir::App(Box::new(Cir::Lit(pf)), Box::new(s_expr.clone()))),
            )),
            Box::new(Cir::Lit(tv)),
        )
    };

    let chain = if let Some(w) = wildcard {
        if named.len() == 1 {
            let false_h = scope.bindings.get("false").copied().unwrap_or(LEAF_ID);
            let test = if let Some(ifk) = is_fork_h {
                mk_lazy_if(
                    cond_h,
                    Cir::App(Box::new(Cir::Lit(ifk)), Box::new(s_expr.clone())),
                    tag_eq(named[0]),
                    Cir::Lit(false_h),
                )
            } else {
                tag_eq(named[0])
            };
            mk_lazy_if(cond_h, test, variant_arm_body(named[0]), w.body_cir.clone())
        } else {
            let else_cir = w.body_cir.clone();
            if let Some(ifk) = is_fork_h {
                let tiny = matches!(else_cir, Cir::Var(_) | Cir::Lit(_));
                let mut fb_fvs = Vec::new();
                let mut fb_seen = FxHashSet::default();
                if !tiny {
                    cir_collect_free_vars(&else_cir, &FxHashSet::default(), &mut fb_fvs, &mut fb_seen);
                }
                if tiny || fb_fvs.is_empty() {
                    let mut inner = else_cir.clone();
                    for k in (0..named.len()).rev() {
                        inner = mk_lazy_if(cond_h, tag_eq(named[k]), variant_arm_body(named[k]), inner);
                    }
                    mk_lazy_if(
                        cond_h,
                        Cir::App(Box::new(Cir::Lit(ifk)), Box::new(s_expr.clone())),
                        inner,
                        else_cir,
                    )
                } else {
                    let mut fb_lam = else_cir;
                    for v in fb_fvs.iter().rev() {
                        fb_lam = Cir::Lam(v.clone(), Box::new(fb_lam));
                    }
                    let fb_var = fresh_for("__fb", &all_bodies_dummy);
                    let mut fb_call = Cir::Var(fb_var.clone());
                    for v in &fb_fvs {
                        fb_call = Cir::App(Box::new(fb_call), Box::new(Cir::Var(v.clone())));
                    }
                    let mut inner = fb_call.clone();
                    for k in (0..named.len()).rev() {
                        inner = mk_lazy_if(cond_h, tag_eq(named[k]), variant_arm_body(named[k]), inner);
                    }
                    let wrapped = mk_lazy_if(
                        cond_h,
                        Cir::App(Box::new(Cir::Lit(ifk)), Box::new(s_expr.clone())),
                        inner,
                        fb_call,
                    );
                    Cir::App(Box::new(Cir::Lam(fb_var, Box::new(wrapped))), Box::new(fb_lam))
                }
            } else {
                let mut inner = else_cir;
                for k in (0..named.len()).rev() {
                    inner = mk_lazy_if(cond_h, tag_eq(named[k]), variant_arm_body(named[k]), inner);
                }
                inner
            }
        }
    } else {
        let mut inner = variant_arm_body(named[named.len() - 1]);
        for k in (0..named.len() - 1).rev() {
            inner = mk_lazy_if(cond_h, tag_eq(named[k]), variant_arm_body(named[k]), inner);
        }
        inner
    };

    Ok(if wrap_scrut {
        Cir::App(Box::new(Cir::Lam(s_var, Box::new(chain))), Box::new(cond_cir))
    } else {
        chain
    })
}

fn eval_expr_with_cir(
    arena: &mut Arena,
    scope: &ModScope,
    e: &Expr,
    budget: &mut i64,
) -> Result<(u32, Cir), String> {
    let cir = elab_expr_cir(arena, scope, &FxHashSet::default(), e, budget)?;
    let flat = eliminate_lams(arena, cir.clone());
    let wm = arena.node_count();
    let saved_free = if !arena.has_open_scopes() { arena.take_free_list() } else { Vec::new() };
    let res = cir_to_tree(arena, &flat, budget);
    let v = match res {
        Ok(mut v) => {
            if !arena.has_open_scopes() && arena.node_count().saturating_sub(wm) > 250_000 {
                let mut roots = [v];
                arena.gc_compact(wm, &mut roots);
                v = roots[0];
            }
            arena.restore_free_list(saved_free);
            v
        }
        Err(err) => {
            if !arena.has_open_scopes() && arena.node_count().saturating_sub(wm) > 250_000 {
                arena.gc_compact(wm, &mut []);
            }
            arena.restore_free_list(saved_free);
            return Err(err);
        }
    };
    Ok((v, cir))
}

fn eval_expr(arena: &mut Arena, scope: &ModScope, e: &Expr, budget: &mut i64) -> Result<u32, String> {
    Ok(eval_expr_with_cir(arena, scope, e, budget)?.0)
}

fn build_record_tree(
    arena: &mut Arena,
    scope: &ModScope,
    kvs: &[(String, u32)],
    budget: &mut i64,
) -> Result<u32, String> {
    if scope.sugar_lookup(arena, "make_record").is_none() || scope.sugar_lookup(arena, "list_const").is_none() {
        return Ok(LEAF_ID);
    }
    let rec_e = Expr::Record(kvs.iter().map(|(k, v)| (k.clone(), Expr::Lit(*v))).collect());
    eval_expr(arena, scope, &rec_e, budget)
}

fn items_has_exports(items: &[Item]) -> bool {
    for it in items {
        match it {
            Item::Def { .. } | Item::GuardDef { .. } | Item::Export(_) => return true,
            Item::RawBlock(xs) | Item::ItemGroup(xs) => {
                if items_has_exports(xs) {
                    return true;
                }
            }
            _ => {}
        }
    }
    false
}

fn filter_raw_items(items: Vec<Item>) -> Vec<Item> {
    items.into_iter().filter(|it| matches!(it, Item::RawBlock(_))).collect()
}

fn extract_rectype_defaults(
    arena: &mut Arena,
    scope: &ModScope,
    e: &Expr,
    budget: &mut i64,
    out: &mut Vec<(String, u32)>,
) {
    match e {
        Expr::RecType(fs) => {
            for f in fs {
                if let Some(df) = &f.default {
                    if let Ok(v) = eval_expr(arena, scope, df, budget) {
                        out.push((f.name.clone(), v));
                    }
                }
            }
        }
        Expr::App(l, r) => {
            extract_rectype_defaults(arena, scope, l, budget, out);
            extract_rectype_defaults(arena, scope, r, budget, out);
        }
        Expr::Lam(_, b) => extract_rectype_defaults(arena, scope, b, budget, out),
        _ => {}
    }
}

pub struct Stage0Compiler {
    cache: FxHashMap<(PathBuf, bool, Vec<(String, u32)>), CompiledModule>,
}

impl Default for Stage0Compiler {
    fn default() -> Self {
        Self { cache: FxHashMap::default() }
    }
}

/// Parse `entry` and every module it transitively references via `use`, returning the file count.
pub(crate) fn parse_file_graph(entry: &Path) -> Result<usize, String> {
    fn visit_expr(base: &Path, e: &Expr, out: &mut Vec<PathBuf>) {
        match e {
            Expr::Use { path, fills, .. } => {
                out.push(base.join(path));
                if let Some(fs) = fills {
                    for (_, v) in fs {
                        visit_expr(base, v, out);
                    }
                }
            }
            Expr::App(a, b) | Expr::Pipe(a, b) | Expr::Ann(a, b) | Expr::Arrow(a, b)
            | Expr::BinOp(_, a, b) | Expr::TryBind(_, a, b) | Expr::Let(_, a, b)
            | Expr::LetPair(_, _, a, b) | Expr::LetTup(_, a, b) => {
                visit_expr(base, a, out);
                visit_expr(base, b, out);
            }
            Expr::Lam(_, b) | Expr::Rec(_, b) | Expr::Field(b, _) | Expr::Try(b)
            | Expr::IncDec(_, _, b) | Expr::ImplicitBinder(_, b) => {
                visit_expr(base, b, out);
            }
            Expr::ArrowDef { opt_ty, val, .. } => {
                if let Some(t) = opt_ty {
                    visit_expr(base, t, out);
                }
                visit_expr(base, val, out);
            }
            Expr::If(c, t, e) | Expr::TryIf(c, t, e) | Expr::IfLet(_, c, t, e) => {
                visit_expr(base, c, out);
                visit_expr(base, t, out);
                visit_expr(base, e, out);
            }
            Expr::Match(s, arms) => {
                visit_expr(base, s, out);
                for (_, b) in arms {
                    visit_expr(base, b, out);
                }
            }
            Expr::List(es) | Expr::Tuple(es) => {
                for x in es {
                    visit_expr(base, x, out);
                }
            }
            Expr::ListSpread(es, tl) => {
                for x in es {
                    visit_expr(base, x, out);
                }
                visit_expr(base, tl, out);
            }
            Expr::Record(fs) => {
                for (_, v) in fs {
                    visit_expr(base, v, out);
                }
            }
            Expr::RecordUpdate(b, fs) => {
                visit_expr(base, b, out);
                for (_, v) in fs {
                    visit_expr(base, v, out);
                }
            }
            Expr::RecType(fs) => {
                for f in fs {
                    if let Some(t) = &f.ty {
                        visit_expr(base, t, out);
                    }
                    if let Some(d) = &f.default {
                        visit_expr(base, d, out);
                    }
                }
            }
            Expr::SumType(vs) => {
                for (_, ts) in vs {
                    for t in ts {
                        visit_expr(base, t, out);
                    }
                }
            }
            Expr::Pi { dom, cod, .. } => {
                visit_expr(base, dom, out);
                visit_expr(base, cod, out);
            }
            Expr::Lit(_) | Expr::Leaf | Expr::Num(_) | Expr::Str(_) | Expr::TagLit { .. }
            | Expr::Var(_) | Expr::Sugar(_) => {}
        }
    }
    fn visit_item(base: &Path, it: &Item, out: &mut Vec<PathBuf>) {
        match it {
            Item::Open(e) | Item::Export(e) => visit_expr(base, e, out),
            Item::RawBlock(its) | Item::ItemGroup(its) | Item::MutualBlock(its)
            | Item::ImplBlock(_, its) => {
                for x in its {
                    visit_item(base, x, out);
                }
            }
            Item::Let { opt_ty, val, .. } | Item::Def { opt_ty, val, .. } => {
                if let Some(t) = opt_ty {
                    visit_expr(base, t, out);
                }
                visit_expr(base, val, out);
            }
            Item::GuardDef { guard, opt_ty, val, .. } => {
                visit_expr(base, guard, out);
                if let Some(t) = opt_ty {
                    visit_expr(base, t, out);
                }
                visit_expr(base, val, out);
            }
            Item::Given { opt_ty, opt_df, .. } => {
                if let Some(t) = opt_ty {
                    visit_expr(base, t, out);
                }
                if let Some(d) = opt_df {
                    visit_expr(base, d, out);
                }
            }
            Item::Test(a, b) => {
                visit_expr(base, a, out);
                visit_expr(base, b, out);
            }
            Item::RecordDecl { .. } | Item::DataDecl { .. } => {}
        }
    }
    let mut seen = FxHashSet::default();
    let mut queue = vec![entry.to_path_buf()];
    while let Some(p) = queue.pop() {
        let canon = std::fs::canonicalize(&p).unwrap_or(p);
        if !seen.insert(canon.clone()) {
            continue;
        }
        let src = std::fs::read_to_string(&canon)
            .map_err(|e| format!("stage0: cannot read {}: {e}", canon.display()))?;
        let toks = tokenize(&src).map_err(|e| format!("{}: {e}", canon.display()))?;
        let mut parser = Parser::new(&toks);
        let raw_items = parser.parse_items().map_err(|e| format!("{}: {e}", canon.display()))?;
        let base = canon.parent().unwrap_or_else(|| Path::new("."));
        for it in &raw_items {
            visit_item(base, it, &mut queue);
        }
    }
    Ok(seen.len())
}

impl Stage0Compiler {
    pub(crate) fn compile_file(
        &mut self,
        arena: &mut Arena,
        path: &Path,
        is_raw: bool,
        fills: Vec<(String, u32)>,
    ) -> Result<CompiledModule, String> {
        let mut stack = FxHashSet::default();
        let mut budget = 20_000_000_000i64;
        self.compile_file_rec(arena, path, is_raw, fills, &mut stack, &mut budget)
    }

    fn compile_file_rec(
        &mut self,
        arena: &mut Arena,
        path: &Path,
        is_raw: bool,
        fills: Vec<(String, u32)>,
        stack: &mut FxHashSet<(PathBuf, bool)>,
        budget: &mut i64,
    ) -> Result<CompiledModule, String> {
        let canon = std::fs::canonicalize(path).unwrap_or_else(|_| path.to_path_buf());
        let cache_key = (canon.clone(), is_raw, fills.clone());
        if let Some(hit) = self.cache.get(&cache_key) {
            return Ok(hit.clone());
        }
        let stack_key = (canon.clone(), is_raw);
        if !stack.insert(stack_key.clone()) {
            return Err(format!("stage0: import cycle on {}", canon.display()));
        }

        let src = std::fs::read_to_string(&canon)
            .map_err(|e| format!("stage0: cannot read {}: {e}", canon.display()))?;
        let toks = tokenize(&src).map_err(|e| format!("{}: {e}", canon.display()))?;
        let mut parser = Parser::new(&toks);
        let raw_items = parser.parse_items().map_err(|e| format!("{}: {e}", canon.display()))?;
        let desugared = desugar_items(raw_items);
        let active = if is_raw { filter_raw_items(desugared) } else { desugared };
        let is_barrel = !items_has_exports(&active);

        let base_dir = canon.parent().unwrap_or_else(|| Path::new(".")).to_path_buf();
        let mut scope = ModScope::new(is_raw, is_barrel);
        let fill_map: FxHashMap<String, u32> = fills.into_iter().collect();

        let res = self.exec_items(arena, &base_dir, &mut scope, &active, &fill_map, stack, budget);
        stack.remove(&stack_key);
        res.map_err(|e| format!("{}: {e}", canon.display()))?;

        // Deduplicate exports keeping last value per name (preserving order of last appearance or first)
        let mut seen_exp = BTreeMap::new();
        for (idx, (k, v)) in scope.exports_order.iter().enumerate() {
            seen_exp.insert(k.clone(), (idx, *v));
        }
        let mut exports_vec: Vec<(usize, String, u32)> =
            seen_exp.into_iter().map(|(k, (i, v))| (i, k, v)).collect();
        exports_vec.sort_by_key(|(i, _, _)| *i);
        let exports: Vec<(String, u32)> = exports_vec.into_iter().map(|(_, k, v)| (k, v)).collect();
        let all_bindings: Vec<(String, u32)> = scope.bindings.into_iter().collect();

        let compiled = CompiledModule {
            exports,
            all_bindings,
            core_map: scope.core_map,
            export_cirs: scope.export_cirs,
            rec_meta: scope.rec_meta,
            tag_vals: scope.tag_vals,
            methods: scope.methods,
            param_meta: scope.param_meta,
            tests: scope.tests,
        };
        self.cache.insert(cache_key, compiled.clone());
        Ok(compiled)
    }

    #[allow(clippy::too_many_arguments)]
    fn exec_items(
        &mut self,
        arena: &mut Arena,
        base_dir: &Path,
        scope: &mut ModScope,
        items: &[Item],
        fills: &FxHashMap<String, u32>,
        stack: &mut FxHashSet<(PathBuf, bool)>,
        budget: &mut i64,
    ) -> Result<(), String> {
        for it in items {
            match it {
                Item::RawBlock(xs) => {
                    let prev = scope.raw_mode;
                    scope.raw_mode = true;
                    let r = self.exec_items(arena, base_dir, scope, xs, fills, stack, budget);
                    scope.raw_mode = prev;
                    r?;
                }
                Item::ItemGroup(xs) => {
                    self.exec_items(arena, base_dir, scope, xs, fills, stack, budget)?;
                }
                Item::Open(e) => match e {
                    Expr::Use { path, is_raw, fills: opt_fs } => {
                        let dep_fills = self.eval_opt_fills(arena, scope, opt_fs, budget)?;
                        let dep_p = base_dir.join(path);
                        let dep_mod = self.compile_file_rec(arena, &dep_p, *is_raw, dep_fills, stack, budget)?;
                        scope.splice_mod(arena, &dep_mod);
                    }
                    Expr::Var(nm) => {
                        let fields = scope
                            .rec_meta
                            .get(nm)
                            .cloned()
                            .ok_or_else(|| format!("open: unknown record '{nm}'"))?;
                        for (k, v) in fields {
                            scope.bind(arena, k, v, !scope.is_barrel);
                        }
                    }
                    _ => return Err("open: unsupported target expression".into()),
                },
                Item::Export(e) => match e {
                    Expr::Var(nm) => {
                        let fields = scope
                            .rec_meta
                            .get(nm)
                            .cloned()
                            .ok_or_else(|| format!("export: unknown record '{nm}'"))?;
                        for (k, v) in fields {
                            scope.exports_order.push((k, v));
                        }
                    }
                    Expr::Record(fs) => {
                        for (k, ve) in fs {
                            let v = eval_expr(arena, scope, ve, budget)?;
                            scope.exports_order.push((k.clone(), v));
                        }
                    }
                    other => {
                        let bval = eval_expr(arena, scope, other, budget)?;
                        let Node::Fork(tag_h, entries_h) = arena.node(bval) else {
                            return Err("export: expected Bundle".into());
                        };
                        let tag_s = arena.decode_disp_string(tag_h).unwrap_or_default();
                        if tag_s == "BundleError" {
                            let msg = arena.decode_disp_string(entries_h).unwrap_or_default();
                            return Err(format!("export BundleError: {msg}"));
                        }
                        if tag_s != "Bundle" {
                            return Err(format!("export: expected Bundle, got {tag_s:?}"));
                        }
                        let mut dflts = Vec::new();
                        extract_rectype_defaults(arena, scope, other, budget, &mut dflts);
                        let mut cur = entries_h;
                        while let Node::Fork(entry_h, tl) = arena.node(cur) {
                            if let Node::Fork(nm_h, rest_h) = arena.node(entry_h) {
                                if let Some(nm) = arena.decode_disp_string(nm_h) {
                                    if let Node::Fork(val_h, ty_meta) = arena.node(rest_h) {
                                        scope.bind(arena, nm.clone(), val_h, false);
                                        if let Node::Fork(_opt_ty, meta_h) = arena.node(ty_meta) {
                                            let mut mc = meta_h;
                                            let mut tv_opt = None;
                                            let mut vt_opt: Option<(String, usize)> = None;
                                            let mut params_len = 0usize;
                                            while let Node::Fork(mh, mtl) = arena.node(mc) {
                                                if let Node::Fork(mk_h, mp_h) = arena.node(mh) {
                                                    let mk = arena.decode_disp_string(mk_h).unwrap_or_default();
                                                    match mk.as_str() {
                                                        "TagVal" => tv_opt = Some(mp_h),
                                                        "Variant" => {
                                                            if let Node::Fork(_, vrest) = arena.node(mp_h) {
                                                                if let Node::Fork(vtag_h, fdescs_h) = arena.node(vrest) {
                                                                    if let Some(vt) = arena.decode_disp_string(vtag_h) {
                                                                        let mut n = 0usize;
                                                                        let mut fc = fdescs_h;
                                                                        while let Node::Fork(_, ftl) = arena.node(fc) {
                                                                            n += 1;
                                                                            fc = ftl;
                                                                        }
                                                                        vt_opt = Some((vt, n));
                                                                    }
                                                                }
                                                            }
                                                        }
                                                        "Method" => {
                                                            if let Node::Fork(_, mrest) = arena.node(mp_h) {
                                                                if let Node::Fork(mf_h, _) = arena.node(mrest) {
                                                                    if let Some(mf) = arena.decode_disp_string(mf_h) {
                                                                        scope.methods.insert(mf, val_h);
                                                                    }
                                                                }
                                                            }
                                                        }
                                                        "Params" => {
                                                            let mut pnames = Vec::new();
                                                            let mut pc = mp_h;
                                                            while let Node::Fork(ph, ptl) = arena.node(pc) {
                                                                if let Some(ps) = arena.decode_disp_string(ph) {
                                                                    pnames.push(ps);
                                                                }
                                                                pc = ptl;
                                                            }
                                                            params_len = pnames.len();
                                                            scope.param_meta.insert(nm.clone(), (pnames, dflts.clone()));
                                                        }
                                                        _ => {}
                                                    }
                                                }
                                                mc = mtl;
                                            }
                                            if let Some((vt, n_fields)) = &vt_opt {
                                                if *n_fields > 0 {
                                                    let tag_v = tv_opt.unwrap_or_else(|| arena.encode_disp_string(vt));
                                                    let mk_payload = |cnt: usize| -> Cir {
                                                        let mut cur = Cir::Var("v".repeat(cnt));
                                                        for i in (1..cnt).rev() {
                                                            cur = Cir::App(
                                                                Box::new(Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(Cir::Var("v".repeat(i))))),
                                                                Box::new(cur),
                                                            );
                                                        }
                                                        cur
                                                    };
                                                    let mut cir = Cir::App(
                                                        Box::new(Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(Cir::Lit(tag_v)))),
                                                        Box::new(mk_payload(*n_fields)),
                                                    );
                                                    for i in (1..=*n_fields).rev() {
                                                        cir = Cir::Lam("v".repeat(i), Box::new(cir));
                                                    }
                                                    let flat = eliminate_lams(arena, cir.clone());
                                                    if cir_to_tree(arena, &flat, budget).ok() == Some(val_h) {
                                                        scope.record_core(val_h, cir);
                                                    }
                                                }
                                            } else if params_len > 0 {
                                                let mut cur = Cir::Var("v".repeat(params_len));
                                                for i in (1..params_len).rev() {
                                                    cur = Cir::App(
                                                        Box::new(Cir::App(Box::new(Cir::Lit(LEAF_ID)), Box::new(Cir::Var("v".repeat(i))))),
                                                        Box::new(cur),
                                                    );
                                                }
                                                let mut cir = cur;
                                                for i in (1..=params_len).rev() {
                                                    cir = Cir::Lam("v".repeat(i), Box::new(cir));
                                                }
                                                let flat = eliminate_lams(arena, cir.clone());
                                                if cir_to_tree(arena, &flat, budget).ok() == Some(val_h) {
                                                    scope.record_core(val_h, cir);
                                                }
                                            }
                                            if let Some(tv) = tv_opt {
                                                scope.tag_vals.insert(nm.clone(), tv);
                                                if let Some((vt, _)) = vt_opt {
                                                    scope.tag_vals.insert(vt, tv);
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                            cur = tl;
                        }
                    }
                },
                Item::Given { name, opt_df, .. } => {
                    if let Some(&v) = fills.get(name) {
                        scope.bind(arena, name.clone(), v, true);
                    } else if let Some(df) = opt_df {
                        self.bind_decl(arena, base_dir, scope, name, df, true, stack, budget)?;
                    } else {
                        return Err(format!("missing required given fill '{name}'"));
                    }
                }
                Item::Let { name, val, .. } => {
                    self.bind_decl(arena, base_dir, scope, name, val, true, stack, budget)?;
                }
                Item::Def { name, val, .. } => {
                    self.bind_decl(arena, base_dir, scope, name, val, false, stack, budget)?;
                }
                Item::GuardDef { name, val, .. } => {
                    self.bind_decl(arena, base_dir, scope, name, val, false, stack, budget)?;
                }
                Item::Test(lhs, rhs) => {
                    let lv = eval_expr(arena, scope, lhs, budget)?;
                    let rv = eval_expr(arena, scope, rhs, budget)?;
                    scope.tests.push((lv, rv));
                }
                Item::MutualBlock(_) | Item::ImplBlock(_, _) | Item::RecordDecl { .. } | Item::DataDecl { .. } => {
                    return Err("stage0: undesugared item reached executor".into());
                }
            }
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn bind_decl(
        &mut self,
        arena: &mut Arena,
        base_dir: &Path,
        scope: &mut ModScope,
        name: &str,
        val_e: &Expr,
        is_priv: bool,
        stack: &mut FxHashSet<(PathBuf, bool)>,
        budget: &mut i64,
    ) -> Result<(), String> {
        match val_e {
            Expr::Use { path, is_raw, fills } => {
                let dep_fills = self.eval_opt_fills(arena, scope, fills, budget)?;
                let dep_p = base_dir.join(path);
                let dep_mod = self.compile_file_rec(arena, &dep_p, *is_raw, dep_fills, stack, budget)?;
                scope.merge_core_map(&dep_mod.core_map);
                let rec_v = build_record_tree(arena, scope, &dep_mod.exports, budget)?;
                scope.rec_meta.insert(name.to_string(), dep_mod.exports);
                scope.bind(arena, name.to_string(), rec_v, is_priv);
                Ok(())
            }
            Expr::Record(fs) => {
                let mut kvs = Vec::with_capacity(fs.len());
                for (k, ve) in fs {
                    let v = eval_expr(arena, scope, ve, budget)?;
                    kvs.push((k.clone(), v));
                }
                let rec_v = build_record_tree(arena, scope, &kvs, budget)?;
                scope.rec_meta.insert(name.to_string(), kvs);
                scope.bind(arena, name.to_string(), rec_v, is_priv);
                Ok(())
            }
            other => {
                let (v, cir) = eval_expr_with_cir(arena, scope, other, budget)?;
                scope.record_core(v, cir.clone());
                if !is_priv {
                    scope.export_cirs.push((name.to_string(), cir));
                }
                scope.bind(arena, name.to_string(), v, is_priv);
                Ok(())
            }
        }
    }

    fn eval_opt_fills(
        &self,
        arena: &mut Arena,
        scope: &ModScope,
        opt_fs: &Option<Vec<(String, Expr)>>,
        budget: &mut i64,
    ) -> Result<Vec<(String, u32)>, String> {
        let mut out = Vec::new();
        if let Some(fs) = opt_fs {
            for (k, ve) in fs {
                let v = eval_expr(arena, scope, ve, budget)?;
                out.push((k.clone(), v));
            }
        }
        Ok(out)
    }
}
