// wasm-cli: standalone Rust runner for Wasm-0/1 programs AND pure-Disp IO (`Eff`) images
// with ZERO Node.js or TypeScript required.
//
//   wasm-cli list                                    named example programs
//   wasm-cli run     PROG [ARG…] [--fuel N] [--mem W,W,…]   graded run + native run
//   wasm-cli emit    PROG [-o FILE]                  the .wasm module (stdout by default)
//   wasm-cli bench   PROG [ARG…] [--reps N] [--fuel N] [--mem W,W,…]
//   wasm-cli tree    PROG                            the program's tree, in ternary
//   wasm-cli disp-io IMAGE.dag [--allow-read=PATH] [--allow-write=PATH] [--allow-env=KEY]
//                              [--allow-all-io] [--record-io=FILE] [--replay-io=FILE]
//                              [-- <program args...>]
//   wasm-cli pack    IMAGE.dag -o OUT_BIN [--allow-read=PATH] [--allow-write=PATH]
//                              [--allow-env=KEY] [--allow-rand] [--allow-all-io]
//
// PROG is a name from `list`, or @FILE holding a WFunc tree in ternary.

use std::io::{Read, Seek, SeekFrom, Write};
use std::path::PathBuf;
use std::process::exit;
use wasm_eval::io::{
    CapabilityGuardedHost, IoCapabilities, IoTraceRecord, OsIoHost, RecordingIoHost, ReplayIoHost,
};
use wasm_eval::wasm::{emit, grade, jit::WasmJit, measure, programs, WFunc};

fn die(msg: &str) -> ! {
    eprintln!("wasm-cli: {msg}");
    exit(2)
}

fn load(prog: &str) -> WFunc {
    if let Some(path) = prog.strip_prefix('@') {
        let text = std::fs::read(path).unwrap_or_else(|e| die(&format!("{path}: {e}")));
        let trimmed: Vec<u8> = text.into_iter().filter(|b| !b.is_ascii_whitespace()).collect();
        wasm_eval::decode_ternary_func(&trimmed).unwrap_or_else(|| die(&format!("{path}: not a WFunc tree")))
    } else {
        programs::by_name(prog).unwrap_or_else(|| die(&format!("unknown program {prog:?} (try `wasm-cli list`)")))
    }
}

struct Opts {
    args: Vec<u64>,
    mem: Vec<u64>,
    fuel: u64,
    reps: u32,
    out: Option<String>,
}

fn word(s: &str) -> u64 {
    s.parse().unwrap_or_else(|_| die(&format!("not a u64: {s:?}")))
}

fn opts(rest: &[String]) -> Opts {
    let mut o = Opts { args: Vec::new(), mem: Vec::new(), fuel: u64::MAX, reps: 100_000, out: None };
    let mut it = rest.iter();
    while let Some(a) = it.next() {
        let mut val = || it.next().unwrap_or_else(|| die(&format!("{a} needs a value"))).clone();
        match a.as_str() {
            "--fuel" => o.fuel = word(&val()),
            "--reps" => o.reps = word(&val()) as u32,
            "--mem" => o.mem = val().split(',').filter(|s| !s.is_empty()).map(word).collect(),
            "-o" => o.out = Some(val()),
            _ => o.args.push(word(a)),
        }
    }
    o
}

const EMBED_MAGIC: &[u8; 8] = b"DISPB001";

fn json_escape(s: &str) -> String {
    let mut out = String::with_capacity(s.len() + 2);
    out.push('"');
    for ch in s.chars() {
        match ch {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

fn serialize_trace(trace: &[IoTraceRecord]) -> String {
    let mut out = String::from("[\n");
    for (i, r) in trace.iter().enumerate() {
        if i > 0 {
            out.push_str(",\n");
        }
        out.push_str("  {\"op\":");
        out.push_str(&json_escape(&r.op));
        out.push_str(",\"arg\":");
        out.push_str(&json_escape(&r.arg));
        out.push_str(",\"response\":");
        out.push_str(&json_escape(&r.response));
        out.push('}');
    }
    out.push_str("\n]\n");
    out
}

fn parse_json_string(bytes: &[u8], pos: &mut usize) -> Option<String> {
    while *pos < bytes.len() && bytes[*pos].is_ascii_whitespace() {
        *pos += 1;
    }
    if *pos >= bytes.len() || bytes[*pos] != b'"' {
        return None;
    }
    *pos += 1;
    let mut out = String::new();
    while *pos < bytes.len() {
        let b = bytes[*pos];
        *pos += 1;
        if b == b'"' {
            return Some(out);
        }
        if b == b'\\' {
            if *pos >= bytes.len() {
                return None;
            }
            let esc = bytes[*pos];
            *pos += 1;
            match esc {
                b'"' => out.push('"'),
                b'\\' => out.push('\\'),
                b'/' => out.push('/'),
                b'n' => out.push('\n'),
                b'r' => out.push('\r'),
                b't' => out.push('\t'),
                b'b' => out.push('\u{0008}'),
                b'f' => out.push('\u{000c}'),
                b'u' => {
                    if *pos + 4 > bytes.len() {
                        return None;
                    }
                    let hex = std::str::from_utf8(&bytes[*pos..*pos + 4]).ok()?;
                    let code = u32::from_str_radix(hex, 16).ok()?;
                    *pos += 4;
                    if let Some(ch) = char::from_u32(code) {
                        out.push(ch);
                    }
                }
                other => out.push(other as char),
            }
        } else {
            let start = *pos - 1;
            let s = std::str::from_utf8(&bytes[start..]).ok()?;
            let ch = s.chars().next()?;
            out.push(ch);
            *pos = start + ch.len_utf8();
        }
    }
    None
}

fn parse_trace_json(text: &str) -> Option<Vec<IoTraceRecord>> {
    let bytes = text.as_bytes();
    let mut pos = 0usize;
    let skip_ws = |p: &mut usize| {
        while *p < bytes.len() && bytes[*p].is_ascii_whitespace() {
            *p += 1;
        }
    };
    skip_ws(&mut pos);
    if bytes.get(pos) != Some(&b'[') {
        return None;
    }
    pos += 1;
    let mut out = Vec::new();
    loop {
        skip_ws(&mut pos);
        if bytes.get(pos) == Some(&b']') {
            return Some(out);
        }
        if bytes.get(pos) != Some(&b'{') {
            return None;
        }
        pos += 1;
        let mut op = String::new();
        let mut arg = String::new();
        let mut response = String::new();
        loop {
            skip_ws(&mut pos);
            if bytes.get(pos) == Some(&b'}') {
                pos += 1;
                break;
            }
            let key = parse_json_string(bytes, &mut pos)?;
            skip_ws(&mut pos);
            if bytes.get(pos) != Some(&b':') {
                return None;
            }
            pos += 1;
            let val = parse_json_string(bytes, &mut pos)?;
            match key.as_str() {
                "op" => op = val,
                "arg" => arg = val,
                "response" => response = val,
                _ => {}
            }
            skip_ws(&mut pos);
            if bytes.get(pos) == Some(&b',') {
                pos += 1;
            }
        }
        out.push(IoTraceRecord { op, arg, response });
        skip_ws(&mut pos);
        if bytes.get(pos) == Some(&b',') {
            pos += 1;
        }
    }
}

fn parse_trace(text: &str) -> Vec<IoTraceRecord> {
    if let Some(records) = parse_trace_json(text) {
        return records;
    }
    let unesc = |s: &str| -> String {
        let mut out = String::with_capacity(s.len());
        let mut chars = s.chars();
        while let Some(c) = chars.next() {
            if c == '\\' {
                match chars.next() {
                    Some('n') => out.push('\n'),
                    Some('t') => out.push('\t'),
                    Some('0') => out.push('\0'),
                    Some('\\') => out.push('\\'),
                    Some(other) => { out.push('\\'); out.push(other); }
                    None => out.push('\\'),
                }
            } else {
                out.push(c);
            }
        }
        out
    };
    let mut out = Vec::new();
    for line in text.lines() {
        if line.is_empty() { continue; }
        let parts: Vec<&str> = line.splitn(3, '\t').collect();
        if parts.len() == 3 {
            out.push(IoTraceRecord { op: unesc(parts[0]), arg: unesc(parts[1]), response: unesc(parts[2]) });
        }
    }
    out
}

fn exec_disp_io_with_caps(
    img_text: &str,
    caps: IoCapabilities,
    prog_args: Vec<String>,
    record_path: Option<String>,
    replay_path: Option<String>,
) {
    let max_ops = 10_000_000u64;
    let step_budget = 10_000_000_000i64;

    let res = if let Some(rp) = replay_path {
        let trace_txt = std::fs::read_to_string(&rp).unwrap_or_else(|e| die(&format!("{rp}: {e}")));
        let mut host = ReplayIoHost::new(parse_trace(&trace_txt), "replay");
        let r = wasm_eval::run_disp_io_image(img_text, &mut host, max_ops, step_budget);
        if !host.stdout.is_empty() {
            let _ = std::io::stdout().write_all(&host.stdout);
        }
        if !host.stderr.is_empty() {
            let _ = std::io::stderr().write_all(&host.stderr);
        }
        r
    } else {
        let cwd_pb = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
        let cwd_str = cwd_pb.to_string_lossy().into_owned();
        let os_host = OsIoHost::new_with_args(Some(cwd_pb), prog_args, false, None);
        let guarded = CapabilityGuardedHost::new(os_host, caps, cwd_str);
        if let Some(rec_p) = record_path {
            let mut rec = RecordingIoHost::new(guarded);
            let r = wasm_eval::run_disp_io_image(img_text, &mut rec, max_ops, step_budget);
            if let Err(e) = std::fs::write(&rec_p, serialize_trace(&rec.trace)) {
                die(&format!("failed writing IO trace {rec_p}: {e}"));
            }
            r
        } else {
            let mut guarded = guarded;
            wasm_eval::run_disp_io_image(img_text, &mut guarded, max_ops, step_budget)
        }
    };

    match res {
        Ok(out) => {
            if out.exit_code != 0 {
                exit(out.exit_code);
            }
        }
        Err(e) => die(&e),
    }
}

fn read_embedded_payload_from_exe(exe_path: &std::path::Path) -> Option<(usize, String)> {
    let mut f = std::fs::File::open(exe_path).ok()?;
    let file_len = f.metadata().ok()?.len();
    if file_len < 16 {
        return None;
    }
    f.seek(SeekFrom::End(-16)).ok()?;
    let mut trailer = [0u8; 16];
    f.read_exact(&mut trailer).ok()?;
    if &trailer[8..16] != EMBED_MAGIC {
        return None;
    }
    let payload_len = u64::from_le_bytes(trailer[0..8].try_into().ok()?);
    if payload_len + 16 > file_len {
        return None;
    }
    let stub_len = (file_len - 16 - payload_len) as usize;
    f.seek(SeekFrom::Start(stub_len as u64)).ok()?;
    let mut buf = vec![0u8; payload_len as usize];
    f.read_exact(&mut buf).ok()?;
    let payload = String::from_utf8(buf).ok()?;
    Some((stub_len, payload))
}

fn try_run_embedded_binary() -> bool {
    let Ok(exe) = std::env::current_exe() else { return false };
    let Some((_, payload)) = read_embedded_payload_from_exe(&exe) else { return false };
    let mut caps = IoCapabilities::default_stdio();
    caps.allow_args = true;
    caps.allow_cwd = true;

    let mut lines = payload.split('\n');
    if lines.next() != Some("DISP_EMBED_V1") {
        die("corrupt embedded Disp binary header");
    }
    let mut header_end_byte = "DISP_EMBED_V1\n".len();
    let mut found_sep = false;
    for line in lines {
        header_end_byte += line.len() + 1;
        if line == "---" {
            found_sep = true;
            break;
        }
        if line == "ALLOW_ALL_IO" {
            caps = IoCapabilities::allow_all();
        } else if line == "ALLOW_RAND" {
            caps.allow_random = true;
        } else if let Some(v) = line.strip_prefix("ALLOW_READ ") {
            if v == "*" { caps.allow_all_read = true; } else { caps.fs_read_roots.push(v.into()); }
        } else if let Some(v) = line.strip_prefix("ALLOW_WRITE ") {
            if v == "*" { caps.allow_all_write = true; } else { caps.fs_write_roots.push(v.into()); }
        } else if let Some(v) = line.strip_prefix("ALLOW_ENV ") {
            if v == "*" { caps.allow_all_env = true; } else { caps.allow_env_vars.push(v.into()); }
        }
    }
    if !found_sep || header_end_byte > payload.len() {
        die("corrupt embedded Disp binary payload separator");
    }
    let img_text = &payload[header_end_byte..];
    let prog_args: Vec<String> = std::env::args().skip(1).collect();
    let record_path = std::env::var("DISP_RECORD_IO").ok().filter(|s| !s.is_empty());
    let replay_path = std::env::var("DISP_REPLAY_IO").ok().filter(|s| !s.is_empty());
    exec_disp_io_with_caps(img_text, caps, prog_args, record_path, replay_path);
    true
}

fn run_pack_cmd(argv: &[String]) {
    let Some(img_path) = argv.first() else {
        die("usage: wasm-cli pack IMAGE.dag -o OUT_BIN [--allow-read=...] [--allow-write=...] [--allow-env=...] [--allow-rand] [--allow-all-io]");
    };
    let mut out_path: Option<String> = None;
    let mut directives: Vec<String> = Vec::new();
    let mut i = 1usize;
    while i < argv.len() {
        let a = &argv[i];
        if a == "-o" || a == "--out" {
            i += 1;
            out_path = Some(argv.get(i).unwrap_or_else(|| die("-o requires an output path")).clone());
        } else if let Some(v) = a.strip_prefix("-o=") {
            out_path = Some(v.into());
        } else if let Some(v) = a.strip_prefix("--out=") {
            out_path = Some(v.into());
        } else if a == "--allow-all-io" {
            directives.push("ALLOW_ALL_IO".into());
        } else if a == "--allow-rand" {
            directives.push("ALLOW_RAND".into());
        } else if let Some(v) = a.strip_prefix("--allow-read=") {
            directives.push(format!("ALLOW_READ {v}"));
        } else if let Some(v) = a.strip_prefix("--allow-write=") {
            directives.push(format!("ALLOW_WRITE {v}"));
        } else if let Some(v) = a.strip_prefix("--allow-env=") {
            directives.push(format!("ALLOW_ENV {v}"));
        } else {
            die(&format!("unknown pack option: {a}"));
        }
        i += 1;
    }
    let out_path = out_path.unwrap_or_else(|| die("pack requires -o OUT_BIN"));
    let img_text = std::fs::read_to_string(img_path).unwrap_or_else(|e| die(&format!("{img_path}: {e}")));
    let exe = std::env::current_exe().unwrap_or_else(|e| die(&format!("current_exe: {e}")));
    let mut stub_bytes = std::fs::read(&exe).unwrap_or_else(|e| die(&format!("read stub {}: {e}", exe.display())));
    if let Some((stub_len, _)) = read_embedded_payload_from_exe(&exe) {
        stub_bytes.truncate(stub_len);
    }

    let mut payload = String::from("DISP_EMBED_V1\n");
    for d in &directives {
        payload.push_str(d);
        payload.push('\n');
    }
    payload.push_str("---\n");
    payload.push_str(&img_text);

    let payload_bytes = payload.as_bytes();
    let mut out_bytes = Vec::with_capacity(stub_bytes.len() + payload_bytes.len() + 16);
    out_bytes.extend_from_slice(&stub_bytes);
    out_bytes.extend_from_slice(payload_bytes);
    out_bytes.extend_from_slice(&(payload_bytes.len() as u64).to_le_bytes());
    out_bytes.extend_from_slice(EMBED_MAGIC);

    std::fs::write(&out_path, &out_bytes).unwrap_or_else(|e| die(&format!("write {out_path}: {e}")));
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let _ = std::fs::set_permissions(&out_path, std::fs::Permissions::from_mode(0o755));
    }
    println!(
        "packed {} ({:.1} KiB payload, {:.1} MiB total)",
        out_path,
        payload_bytes.len() as f64 / 1024.0,
        out_bytes.len() as f64 / (1024.0 * 1024.0)
    );
}

fn run_disp_io_cmd(argv: &[String]) {
    let Some(img_path) = argv.first() else {
        die("usage: wasm-cli disp-io IMAGE.dag [--allow-read=...] [--allow-write=...] [--allow-all-io] [-- <args...>]");
    };
    let mut caps = IoCapabilities::default_stdio();
    caps.allow_args = true;
    caps.allow_cwd = true;
    let mut record_path: Option<String> = None;
    let mut replay_path: Option<String> = None;
    let mut prog_args: Vec<String> = Vec::new();
    let mut after_sep = false;

    for a in &argv[1..] {
        if after_sep {
            prog_args.push(a.clone());
            continue;
        }
        if a == "--" {
            after_sep = true;
        } else if a == "--allow-all-io" {
            caps = IoCapabilities::allow_all();
        } else if let Some(v) = a.strip_prefix("--allow-read=") {
            if v == "*" { caps.allow_all_read = true; } else { caps.fs_read_roots.push(v.into()); }
        } else if let Some(v) = a.strip_prefix("--allow-write=") {
            if v == "*" { caps.allow_all_write = true; } else { caps.fs_write_roots.push(v.into()); }
        } else if let Some(v) = a.strip_prefix("--allow-env=") {
            if v == "*" { caps.allow_all_env = true; } else { caps.allow_env_vars.push(v.into()); }
        } else if a == "--allow-rand" {
            caps.allow_random = true;
        } else if let Some(v) = a.strip_prefix("--record-io=") {
            record_path = Some(v.into());
        } else if let Some(v) = a.strip_prefix("--replay-io=") {
            replay_path = Some(v.into());
        } else {
            prog_args.push(a.clone());
        }
    }

    let img_text = std::fs::read_to_string(img_path).unwrap_or_else(|e| die(&format!("{img_path}: {e}")));
    exec_disp_io_with_caps(&img_text, caps, prog_args, record_path, replay_path);
}

fn main() {
    if try_run_embedded_binary() {
        return;
    }
    let argv: Vec<String> = std::env::args().skip(1).collect();
    let cmd = argv.first().map(String::as_str).unwrap_or("help");
    if cmd == "disp-io" {
        run_disp_io_cmd(&argv[1..]);
        return;
    }
    if cmd == "pack" {
        run_pack_cmd(&argv[1..]);
        return;
    }
    if cmd == "list" {
        for (name, f) in programs::ALL.iter().chain(programs::TREE.iter()) {
            let f = f();
            let kind = if f.is_tree { " (WTFunc: emit/tree only here)" } else { "" };
            println!("{name:16} arity={} locals={} mem_words={}{kind}", f.arity, f.num_locals, f.mem_words);
        }
        return;
    }
    let Some(prog) = argv.get(1) else { die("usage: wasm-cli list | run|emit|bench|tree PROG …") };
    let f = load(prog);
    let o = opts(&argv[2..]);
    if f.needs_arena() && matches!(cmd, "run" | "bench") {
        die("this program reads trees: run it in a session (WasmSession.wasmMeasureTree)");
    }
    match cmd {
        "run" => {
            let r = grade::run_graded(&f, &o.args, &o.mem, o.fuel);
            println!("graded: status={} value={} ops={} misses={}", r.status.name(), r.value, r.ops, r.misses);
            if !r.mem.is_empty() {
                println!("mem: {:?}", r.mem);
            }
            if r.status == wasm_eval::wasm::WStatus::Fuel {
                println!("native: skipped (out of fuel; native code has none)");
                return;
            }
            let mut j = WasmJit::new().unwrap_or_else(|e| die(&e));
            match j.compile(&f) {
                Ok(id) => {
                    let mut mem = wasm_eval::wasm::initial_memory(&f, &o.mem);
                    let (s, v) = j.run(id, &o.args, &mut mem);
                    let agree = s == r.status && (s != wasm_eval::wasm::WStatus::Done || v == r.value) && mem == r.mem;
                    println!("native: status={} value={} agree={agree}", s.name(), if s == wasm_eval::wasm::WStatus::Done { v } else { 0 });
                }
                Err(e) => println!("native: not compiled ({e})"),
            }
        }
        "emit" => {
            let bytes = emit::emit_wasm_bytes(&f).unwrap_or_else(|e| die(&e));
            match o.out {
                Some(path) => std::fs::write(&path, &bytes).unwrap_or_else(|e| die(&format!("{path}: {e}"))),
                None => std::io::stdout().write_all(&bytes).unwrap_or_else(|e| die(&e.to_string())),
            }
        }
        "bench" => {
            let mut j = WasmJit::new().unwrap_or_else(|e| die(&e));
            let id = j.compile(&f);
            let m = measure(&f, id.as_ref().map(|&id| (&j, id)).map_err(Clone::clone), &o.args, &o.mem, o.fuel, o.reps);
            let g = &m.graded;
            println!("graded: status={} value={} ops={} misses={} {:.1} ns/run", g.status.name(), g.value, g.ops, g.misses, m.grade_ns);
            match &m.jit {
                Ok(n) => println!(
                    "native: status={} value={} agree={} {:.1} ns/run ({:.1}x)",
                    n.status.name(),
                    n.value,
                    n.agree,
                    n.ns,
                    m.grade_ns / n.ns.max(1e-3)
                ),
                Err(e) => println!("native: {e}"),
            }
            if let Some(n) = m.wasm_bytes_len {
                println!("wasm: {n} bytes");
            }
        }
        "tree" => println!("{}", wasm_eval::encode_ternary_func(&f)),
        "egraph" => {
            let r = wasm_eval::wasm::egraph::optimize_func(&f, &wasm_eval::wasm::egraph::EgraphOpts::default());
            println!(
                "egraph: changed={} ops={}->{} eclasses={} enodes={} iters={} saturated={}",
                r.changed, r.ops_before, r.ops_after, r.eclasses, r.enodes, r.iterations, r.saturated
            );
            if !r.rules_used.is_empty() {
                println!("rules: {}", r.rules_used.join(", "));
            }
            for e in &r.explanations {
                println!("  {e}");
            }
            println!("tree: {}", wasm_eval::encode_ternary_func(&r.func));
        }
        _ => die(&format!("unknown command {cmd:?}")),
    }
}
