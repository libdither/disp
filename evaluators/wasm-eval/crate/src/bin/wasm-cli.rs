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
//
// PROG is a name from `list`, or @FILE holding a WFunc tree in ternary.

use std::io::Write;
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

fn serialize_trace(trace: &[IoTraceRecord]) -> String {
    let mut out = String::new();
    for r in trace {
        let esc = |s: &str| s.replace('\\', "\\\\").replace('\n', "\\n").replace('\t', "\\t").replace('\0', "\\0");
        out.push_str(&format!("{}\t{}\t{}\n", esc(&r.op), esc(&r.arg), esc(&r.response)));
    }
    out
}

fn parse_trace(text: &str) -> Vec<IoTraceRecord> {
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
    let max_ops = 10_000_000u64;
    let step_budget = 10_000_000_000i64;

    let res = if let Some(rp) = replay_path {
        let trace_txt = std::fs::read_to_string(&rp).unwrap_or_else(|e| die(&format!("{rp}: {e}")));
        let mut host = ReplayIoHost::new(parse_trace(&trace_txt), "replay");
        let r = wasm_eval::run_disp_io_image(&img_text, &mut host, max_ops, step_budget);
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
            let r = wasm_eval::run_disp_io_image(&img_text, &mut rec, max_ops, step_budget);
            if let Err(e) = std::fs::write(&rec_p, serialize_trace(&rec.trace)) {
                die(&format!("failed writing IO trace {rec_p}: {e}"));
            }
            r
        } else {
            let mut guarded = guarded;
            wasm_eval::run_disp_io_image(&img_text, &mut guarded, max_ops, step_budget)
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

fn main() {
    let argv: Vec<String> = std::env::args().skip(1).collect();
    let cmd = argv.first().map(String::as_str).unwrap_or("help");
    if cmd == "disp-io" {
        run_disp_io_cmd(&argv[1..]);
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
