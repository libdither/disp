//! `disp-boot`: minimal standalone Rust bootstrap & straight-eval audit runner for Disp.
//!
//! Usage:
//!   disp-boot run-file [--raw] [--entry=main] [--allow-all-io] <file.disp> [-- <args...>]
//!   disp-boot test [--raw] <file.disp>
//!   disp-boot bench-x86 --a=HEX --b=HEX --args=U64,U64,U64,U64 [--mem=U64,...] [--reps=N] [--pairs=N] [--samples=N]
//!   disp-boot wire-synth [--max-size=1..12] [--budget=N] [--threads=N]
//!   disp-boot wire-evolve [--gens=N] [--budget=N] [--horizon=N] [--threads=N]
//!   disp-boot wire-track-b --gen=1..4 [--archive-json=PATH] [--threads=N]
//!   disp-boot wire-evolve-study [--threads=N]
//!   disp-boot hash [--raw] <file.disp> <export_name>
//!   disp-boot bootstrap [--root=.] -o <out_elf64>
//!   disp-boot run-dag [--strict-kernel] [--allow-all-io] <image.dag> [-- <args...>]
//!   disp-boot pack <file.disp|image.dag> -o <out_bin> [--raw] [--entry=main] [--allow-all-io]
//!
//! If the binary itself has an appended `DISPB001` payload, it executes that payload directly.

use disp_boot::io::{CapabilityGuardedHost, IoCapabilities, OsIoHost};
use std::io::{Read, Seek, SeekFrom};
use std::path::{Path, PathBuf};
use std::process::exit;

fn die(msg: &str) -> ! {
    eprintln!("disp-boot: {msg}");
    exit(2)
}

fn read_embedded_payload(exe_path: &Path) -> Option<Vec<u8>> {
    let mut f = std::fs::File::open(exe_path).ok()?;
    let file_len = f.metadata().ok()?.len();
    if file_len < 16 {
        return None;
    }
    f.seek(SeekFrom::End(-16)).ok()?;
    let mut trailer = [0u8; 16];
    f.read_exact(&mut trailer).ok()?;
    if &trailer[8..16] != disp_boot::EMBED_MAGIC {
        return None;
    }
    let payload_len = u64::from_le_bytes(trailer[0..8].try_into().ok()?);
    let stub_len = (file_len - 16).checked_sub(payload_len)?;
    f.seek(SeekFrom::Start(stub_len)).ok()?;
    let mut buf = vec![0u8; usize::try_from(payload_len).ok()?];
    f.read_exact(&mut buf).ok()?;
    Some(buf)
}

fn try_run_embedded() -> bool {
    let Ok(exe) = std::env::current_exe() else { return false };
    let Some(payload) = read_embedded_payload(&exe) else { return false };
    let (directives, img_bytes) = disp_boot::parse_embedded_payload(&payload).unwrap_or_else(|e| die(&e));
    let mut caps = IoCapabilities::default_stdio();
    caps.allow_args = true;
    caps.allow_cwd = true;
    let mut strict_kernel = std::env::var("DISP_STRICT_KERNEL").ok().as_deref() == Some("1");
    for line in &directives {
        if line == "ALLOW_ALL_IO" {
            caps = IoCapabilities::allow_all();
        } else if line == "ALLOW_RAND" {
            caps.allow_random = true;
        } else if line == "STRICT_KERNEL" {
            strict_kernel = true;
        } else if let Some(v) = line.strip_prefix("ALLOW_READ ") {
            if v == "*" { caps.allow_all_read = true; } else { caps.fs_read_roots.push(v.into()); }
        } else if let Some(v) = line.strip_prefix("ALLOW_WRITE ") {
            if v == "*" { caps.allow_all_write = true; } else { caps.fs_write_roots.push(v.into()); }
        } else if let Some(v) = line.strip_prefix("ALLOW_ENV ") {
            if v == "*" { caps.allow_all_env = true; } else { caps.allow_env_vars.push(v.into()); }
        }
    }
    let prog_args: Vec<String> = std::env::args().skip(1).collect();
    let cwd = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
    let cwd_s = cwd.to_string_lossy().into_owned();
    let os = OsIoHost::new_with_args(Some(cwd), prog_args, false, None);
    let mut host = CapabilityGuardedHost::new(os, caps, cwd_s);
    match disp_boot::run_disp_io_image_bytes(img_bytes, &mut host, 100_000_000, 100_000_000_000, strict_kernel) {
        Ok(res) => {
            if res.exit_code != 0 {
                exit(res.exit_code);
            }
        }
        Err(e) => die(&e),
    }
    true
}

const USAGE: &str = "usage: disp-boot <run-file|test|hash|bootstrap|run-dag|pack|bench-x86|wire-synth|wire-evolve|wire-evolve-study|wire-track-b> ...";

fn positive(name: &str, value: &str) -> usize {
    value.parse().ok().filter(|&n| n > 0)
        .unwrap_or_else(|| die(&format!("{name} requires a positive integer")))
}

fn main() {
    if try_run_embedded() {
        return;
    }
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.is_empty() {
        die(USAGE);
    }
    match args[0].as_str() {
        "-h" | "--help" | "help" => println!("{USAGE}"),
        "bench-x86" => match bench_x86::run(&args[1..]) {
            Ok(report) => println!("{report}"),
            Err(e) => die(&format!("bench-x86: {e}")),
        },
        "run-file" => {
            let mut is_raw = false;
            let mut entry = "main".to_string();
            let mut caps = IoCapabilities::allow_all();
            let mut file: Option<String> = None;
            let mut prog_args = Vec::new();
            let mut i = 1usize;
            while i < args.len() {
                let a = &args[i];
                if a == "--" {
                    prog_args.extend(args[i + 1..].iter().cloned());
                    break;
                } else if a == "--raw" {
                    is_raw = true;
                } else if a == "--stdio-only" {
                    caps = IoCapabilities::default_stdio();
                    caps.allow_args = true;
                    caps.allow_cwd = true;
                } else if a == "--allow-all-io" {
                    caps = IoCapabilities::allow_all();
                } else if let Some(v) = a.strip_prefix("--entry=") {
                    entry = v.to_string();
                } else if file.is_none() {
                    file = Some(a.clone());
                } else {
                    prog_args.push(a.clone());
                }
                i += 1;
            }
            let file_p = file.unwrap_or_else(|| die("run-file: missing <file.disp>"));
            let cwd = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
            let cwd_s = cwd.to_string_lossy().into_owned();
            let os = OsIoHost::new_with_args(Some(cwd), prog_args, false, None);
            let mut host = CapabilityGuardedHost::new(os, caps, cwd_s);
            match disp_boot::run_disp_file_entry(
                Path::new(&file_p),
                is_raw,
                &entry,
                &mut host,
                100_000_000,
                100_000_000_000,
            ) {
                Ok(r) => {
                    if r.exit_code != 0 {
                        exit(r.exit_code);
                    }
                }
                Err(e) => die(&e),
            }
        }
        "test" => {
            let mut is_raw = false;
            let mut files = Vec::new();
            for a in &args[1..] {
                if a == "--raw" {
                    is_raw = true;
                } else {
                    files.push(a.clone());
                }
            }
            if files.is_empty() {
                die("test: missing <file.disp>");
            }
            let mut any_fail = false;
            for f in files {
                match disp_boot::check_disp_file_tests(Path::new(&f), is_raw) {
                    Ok((p, fail, exps)) => {
                        println!("disp-boot: {f} (exports={exps}, tests={p}/{})", p + fail);
                        if fail > 0 {
                            any_fail = true;
                        }
                    }
                    Err(e) => {
                        eprintln!("disp-boot: FAIL {f}: {e}");
                        any_fail = true;
                    }
                }
            }
            if any_fail {
                exit(1);
            }
        }
        "hash" => {
            let mut is_raw = false;
            let mut rest = Vec::new();
            for a in &args[1..] {
                if a == "--raw" {
                    is_raw = true;
                } else {
                    rest.push(a.clone());
                }
            }
            if rest.len() != 2 {
                die("usage: disp-boot hash [--raw] <file.disp> <export>");
            }
            match disp_boot::hash_disp_export(Path::new(&rest[0]), is_raw, &rest[1]) {
                Ok(h) => println!("{h}"),
                Err(e) => die(&e),
            }
        }
        "bootstrap" => {
            let mut root = PathBuf::from(".");
            let mut out: Option<PathBuf> = None;
            let mut i = 1usize;
            while i < args.len() {
                if let Some(v) = args[i].strip_prefix("--root=") {
                    root = PathBuf::from(v);
                } else if (args[i] == "-o" || args[i] == "--out") && i + 1 < args.len() {
                    out = Some(PathBuf::from(&args[i + 1]));
                    i += 1;
                } else if let Some(v) = args[i].strip_prefix("-o=") {
                    out = Some(PathBuf::from(v));
                }
                i += 1;
            }
            let out_p = out.unwrap_or_else(|| die("usage: disp-boot bootstrap [--root=.] -o <out_elf64>"));
            match disp_boot::bootstrap_elf64_disp(&root, &out_p) {
                Ok(n) => println!("disp-boot: bootstrapped standalone ELF64 {} ({n} bytes)", out_p.display()),
                Err(e) => die(&e),
            }
        }
        "run-dag" => {
            let mut strict = false;
            let mut caps = IoCapabilities::default_stdio();
            caps.allow_args = true;
            caps.allow_cwd = true;
            let mut img: Option<String> = None;
            let mut prog_args = Vec::new();
            let mut i = 1usize;
            while i < args.len() {
                let a = &args[i];
                if a == "--" {
                    prog_args.extend(args[i + 1..].iter().cloned());
                    break;
                } else if a == "--strict-kernel" {
                    strict = true;
                } else if a == "--allow-all-io" {
                    caps = IoCapabilities::allow_all();
                } else if let Some(v) = a.strip_prefix("--allow-read=") {
                    if v == "*" { caps.allow_all_read = true; } else { caps.fs_read_roots.push(v.into()); }
                } else if let Some(v) = a.strip_prefix("--allow-write=") {
                    if v == "*" { caps.allow_all_write = true; } else { caps.fs_write_roots.push(v.into()); }
                } else if let Some(v) = a.strip_prefix("--allow-env=") {
                    if v == "*" { caps.allow_all_env = true; } else { caps.allow_env_vars.push(v.into()); }
                } else if img.is_none() {
                    img = Some(a.clone());
                } else {
                    prog_args.push(a.clone());
                }
                i += 1;
            }
            let img_p = img.unwrap_or_else(|| die("run-dag: missing <image.dag>"));
            let bytes = std::fs::read(&img_p).unwrap_or_else(|e| die(&format!("{img_p}: {e}")));
            let cwd = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
            let cwd_s = cwd.to_string_lossy().into_owned();
            let os = OsIoHost::new_with_args(Some(cwd), prog_args, false, None);
            let mut host = CapabilityGuardedHost::new(os, caps, cwd_s);
            match disp_boot::run_disp_io_image_bytes(&bytes, &mut host, 100_000_000, 100_000_000_000, strict) {
                Ok(r) => {
                    if r.exit_code != 0 {
                        exit(r.exit_code);
                    }
                }
                Err(e) => die(&e),
            }
        }
        "pack" => {
            let mut is_raw = false;
            let mut entry = "main".to_string();
            let mut out: Option<String> = None;
            let mut input: Option<String> = None;
            let mut dirs = Vec::new();
            let mut i = 1usize;
            while i < args.len() {
                let a = &args[i];
                if a == "--raw" {
                    is_raw = true;
                } else if a == "--allow-all-io" {
                    dirs.push("ALLOW_ALL_IO".into());
                } else if a == "--strict-kernel" {
                    dirs.push("STRICT_KERNEL".into());
                } else if let Some(v) = a.strip_prefix("--entry=") {
                    entry = v.into();
                } else if (a == "-o" || a == "--out") && i + 1 < args.len() {
                    out = Some(args[i + 1].clone());
                    i += 1;
                } else if input.is_none() {
                    input = Some(a.clone());
                }
                i += 1;
            }
            let inp = input.unwrap_or_else(|| die("pack: missing input"));
            let out_p = out.unwrap_or_else(|| die("pack: missing -o <out>"));
            let dag = if inp.ends_with(".disp") {
                disp_boot::compile_disp_to_dag_bytes(Path::new(&inp), is_raw, &entry)
                    .unwrap_or_else(|e| die(&e))
            } else {
                std::fs::read(&inp).unwrap_or_else(|e| die(&format!("{inp}: {e}")))
            };
            let exe = std::env::current_exe().unwrap_or_else(|e| die(&format!("current_exe: {e}")));
            let stub = std::fs::read(&exe).unwrap_or_else(|e| die(&format!("read stub: {e}")));
            let packed = disp_boot::pack_embedded_binary(&stub, &dirs, &dag);
            std::fs::write(&out_p, &packed).unwrap_or_else(|e| die(&format!("write {out_p}: {e}")));
            #[cfg(unix)]
            {
                use std::os::unix::fs::PermissionsExt;
                let _ = std::fs::set_permissions(&out_p, std::fs::Permissions::from_mode(0o755));
            }
            println!("disp-boot: packed {out_p} ({} bytes)", packed.len());
        }
        "wire-synth" => {
            let mut max_size = 5usize;
            let mut max_candidates = 100_000u64;
            let mut threads = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(4);
            for a in &args[1..] {
                if let Some(v) = a.strip_prefix("--max-size=") {
                    max_size = v.parse().ok().filter(|n| (1..=12).contains(n))
                        .unwrap_or_else(|| die("--max-size must be in 1..=12"));
                } else if let Some(v) = a.strip_prefix("--budget=") {
                    max_candidates = v.parse().unwrap_or_else(|_| die("invalid --budget"));
                } else if let Some(v) = a.strip_prefix("--threads=") {
                    threads = positive("--threads", v);
                } else {
                    die(&format!("wire-synth: unknown arg {a:?}"));
                }
            }
            match disp_boot::wire::run_synth_benchmark(max_size, max_candidates, threads) {
                Ok(out) => println!("{out}"),
                Err(e) => die(&e),
            }
        }
        "wire-evolve" => {
            let mut generations = 4usize;
            let mut budget = 120usize;
            let mut horizon = 500u64;
            let mut threads = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(4);
            for a in &args[1..] {
                if let Some(v) = a.strip_prefix("--gens=") {
                    generations = positive("--gens", v);
                } else if let Some(v) = a.strip_prefix("--budget=") {
                    budget = v.parse().unwrap_or_else(|_| die("invalid --budget"));
                } else if let Some(v) = a.strip_prefix("--horizon=") {
                    horizon = v.parse().unwrap_or_else(|_| die("invalid --horizon"));
                } else if let Some(v) = a.strip_prefix("--threads=") {
                    threads = positive("--threads", v);
                } else {
                    die(&format!("wire-evolve: unknown arg {a:?}"));
                }
            }
            match disp_boot::wire::run_recursive_evolve(generations, budget, horizon, threads) {
                Ok(out) => println!("{out}"),
                Err(e) => die(&e),
            }
        }
        "wire-track-b" => {
            let mut gen = None;
            let mut archive = None;
            let mut threads = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(4);
            for a in &args[1..] {
                match a.split_once('=') {
                    Some(("--gen", v)) if gen.is_none() => {
                        gen = Some(v.parse().ok().filter(|n| (1..=4).contains(n))
                            .unwrap_or_else(|| die("--gen must be in 1..=4")));
                    }
                    Some(("--archive-json", v)) if archive.is_none() => archive = Some(v),
                    Some(("--threads", v)) => threads = positive("--threads", v),
                    _ => die(&format!("wire-track-b: unknown or repeated arg {a:?}")),
                }
            }
            let gen = gen.unwrap_or_else(|| die("wire-track-b requires --gen=1..4"));
            let json = match archive {
                None => "[]".to_owned(),
                Some("-") => std::io::read_to_string(std::io::stdin()).unwrap_or_else(|e| die(&e.to_string())),
                Some(path) => std::fs::read_to_string(path).unwrap_or_else(|e| die(&format!("{path}: {e}"))),
            };
            match disp_boot::wire::run_track_b(gen, &json, threads) {
                Ok(out) => println!("{out}"),
                Err(e) => die(&e),
            }
        }
        "wire-evolve-study" => {
            let mut threads = std::thread::available_parallelism().map(|n| n.get()).unwrap_or(4);
            for a in &args[1..] {
                if let Some(v) = a.strip_prefix("--threads=") {
                    threads = positive("--threads", v);
                } else {
                    die(&format!("wire-evolve-study: unknown arg {a:?}"));
                }
            }
            match disp_boot::wire::run_evolve_study(threads) {
                Ok(out) => println!("{out}"),
                Err(e) => die(&e),
            }
        }
        other => die(&format!("unknown subcommand {other:?}")),
    }
}

mod bench_x86 {
    use disp_boot::x86::{bench_x86_cycles, X86BenchOpts, X86BenchResult};

    const USAGE: &str = "usage: disp-boot bench-x86 <HEX-A> <HEX-B> --args=N,N,N,N \
        [--mem=N,...] [--reps=N] [--pairs=N] [--samples=1..256]\n\
        Alternatively use --a=HEX --b=HEX. Only run trusted System V x86-64 code.\n\
        delta_cycles = A median - B median. The median delta determines the winner.";

    fn code(s: &str) -> Result<Vec<u8>, String> {
        let s = s.strip_prefix("0x").unwrap_or(s);
        if s.is_empty() || s.len() % 2 != 0 || !s.bytes().all(|b| b.is_ascii_hexdigit()) {
            return Err("expected a nonempty hex string of complete bytes".into());
        }
        Ok((0..s.len())
            .step_by(2)
            .map(|i| u8::from_str_radix(&s[i..i + 2], 16).unwrap())
            .collect())
    }

    fn words(s: &str) -> Result<Vec<u64>, String> {
        s.split(',')
            .map(|word| {
                let n = match word.strip_prefix("0x") {
                    Some(hex) => u64::from_str_radix(hex, 16),
                    None => word.parse(),
                };
                n.map_err(|_| format!("invalid u64 {word:?}"))
            })
            .collect()
    }

    fn count(name: &str, s: &str) -> Result<u32, String> {
        s.parse()
            .ok()
            .filter(|&n| n > 0)
            .ok_or_else(|| format!("{name} requires a positive integer"))
    }

    fn metrics(r: &X86BenchResult) -> String {
        format!(
            concat!(
                "{{\"median_cycles\":{},\"overhead_cycles\":{},\"net_cycles\":{},",
                "\"iqr_cycles\":{},\"min_cycles\":{},\"align_spread_cycles\":{}}}"
            ),
            r.median_cycles,
            r.overhead_cycles,
            r.net_cycles,
            r.iqr_cycles,
            r.min_cycles,
            r.align_spread_cycles
        )
    }

    fn paired(
        pairs: u32,
        mut measure: impl FnMut(usize) -> Result<X86BenchResult, String>,
    ) -> Result<String, String> {
        let mut reports = Vec::new();
        let mut deltas = Vec::new();
        let mut first = None;
        for i in 0..pairs {
            let first_side = (i % 2) as usize;
            let x = measure(first_side)?;
            let y = measure(1 - first_side)?;
            let (order, a, b) = if first_side == 0 {
                ("AB", x, y)
            } else {
                ("BA", y, x)
            };
            if a.value != b.value {
                return Err(format!(
                    "pair {}: value mismatch (A={}, B={})",
                    i + 1,
                    a.value,
                    b.value
                ));
            }
            if a.mem_out != b.mem_out {
                return Err(format!("pair {}: mem_out mismatch", i + 1));
            }
            // Use the raw medians to avoid ties caused by clamping net cycles to zero.
            let delta = a.median_cycles - b.median_cycles;
            deltas.push(delta);
            reports.push(format!(
                r#"{{"order":"{order}","a":{},"b":{},"delta_cycles":{delta}}}"#,
                metrics(&a),
                metrics(&b)
            ));
            let baseline = first.get_or_insert(a);
            if baseline.value != b.value || baseline.mem_out != b.mem_out {
                return Err(format!("pair {}: output changed since pair 1", i + 1));
            }
        }
        let r = first.ok_or("at least one pair is required")?;
        deltas.sort_by(f64::total_cmp);
        let n = deltas.len();
        let median = (deltas[(n - 1) / 2] + deltas[n / 2]) / 2.0;
        let winner = if median < 0.0 {
            "A"
        } else if median > 0.0 {
            "B"
        } else {
            "tie"
        };
        // The CPUID vendor string may contain non-printing bytes.
        let cpu = r
            .cpu_id
            .replace(char::is_control, "\u{fffd}")
            .replace('\\', "\\\\")
            .replace('"', "\\\"");
        Ok(format!(
            concat!(
                "{{\"value\":{},\"mem_out\":{:?},\"counter_kind\":\"{}\",\"cpu_id\":\"{}\",",
                "\"pairs\":[{}],\"median_delta_cycles\":{},\"winner\":\"{}\"}}"
            ),
            r.value,
            r.mem_out,
            r.counter_kind,
            cpu,
            reports.join(","),
            median,
            winner
        ))
    }

    pub(super) fn run(args: &[String]) -> Result<String, String> {
        if args == ["--help"] {
            return Ok(USAGE.into());
        }
        let mut programs = [None, None];
        let mut inputs = None;
        let mut mem = Vec::new();
        let mut pairs = 6;
        let mut opts = X86BenchOpts {
            inner_reps: 1024,
            sandbox_timeout_ms: Some(5000),
            ..Default::default()
        };
        for arg in args {
            let (name, value) = arg.split_once('=').unwrap_or(("", arg));
            match name {
                "--a" if programs[0].is_none() => programs[0] = Some(code(value)?),
                "--b" if programs[1].is_none() => programs[1] = Some(code(value)?),
                "" if !arg.starts_with('-') => {
                    let slot = programs.iter_mut().find(|p| p.is_none()).ok_or(USAGE)?;
                    *slot = Some(code(value)?);
                }
                "--args" => inputs = Some(words(value)?),
                "--mem" if value.is_empty() => mem.clear(),
                "--mem" => mem = words(value)?,
                "--reps" => opts.inner_reps = count(name, value)?,
                "--pairs" => pairs = count(name, value)?,
                "--samples" => {
                    opts.samples = count(name, value)?;
                    if opts.samples > 256 {
                        return Err("--samples exceeds the harness limit of 256".into());
                    }
                }
                _ => return Err(format!("invalid argument {arg:?}\n{USAGE}")),
            }
        }
        let [Some(a), Some(b)] = programs else {
            return Err(USAGE.into());
        };
        let inputs = inputs.filter(|v| v.len() == 4).ok_or(USAGE)?;
        #[cfg(target_os = "linux")]
        {
            // Pin all forked measurements to the same logical CPU.
            unsafe extern "C" {
                fn sched_getcpu() -> i32;
            }
            let cpu = unsafe { sched_getcpu() };
            if cpu >= 0 {
                opts.pin_core = Some(cpu);
            }
        }
        paired(pairs, |side| {
            bench_x86_cycles([&a, &b][side], &inputs, &mem, &opts)
                .map_err(|e| format!("program {}: {e}", ["A", "B"][side]))
        })
    }

    #[cfg(test)]
    mod tests {
        use super::*;

        fn sample(cycles: f64) -> X86BenchResult {
            X86BenchResult {
                value: u64::MAX,
                mem_out: vec![1],
                median_cycles: cycles,
                overhead_cycles: 1.0,
                net_cycles: cycles - 1.0,
                iqr_cycles: 0.0,
                min_cycles: cycles,
                align_medians: vec![cycles],
                align_spread_cycles: 0.0,
                counter_kind: "rdtscp".into(),
                cpu_id: "cpu".into(),
                samples_collected: 1,
            }
        }

        #[test]
        fn paired_order_and_signed_median() {
            let mut order = Vec::new();
            let mut cycles = [8., 10., 20., 14., 99., 1., 6., 4.].into_iter();
            let report = paired(4, |side| {
                order.push(side);
                Ok(sample(cycles.next().unwrap()))
            })
            .unwrap();
            assert_eq!(order, [0, 1, 1, 0, 0, 1, 1, 0]);
            assert!(report.contains(r#""median_delta_cycles":-2,"winner":"A""#));
        }

        #[test]
        fn rejects_mismatches_in_reverse_order() {
            for field in ["value", "mem_out"] {
                let mut count = 0;
                let error = paired(2, |_| {
                    count += 1;
                    let mut r = sample(5.);
                    if count == 4 {
                        if field == "value" {
                            r.value -= 1
                        } else {
                            r.mem_out[0] = 0
                        }
                    }
                    Ok(r)
                })
                .unwrap_err();
                assert!(error.contains(&format!("pair 2: {field} mismatch")));
            }
        }

        #[test]
        fn validates_inputs_before_execution() {
            assert_eq!(code("0x48C3").unwrap(), [0x48, 0xc3]);
            for bad in ["", "0x", "abc", "ffzz", "é"] {
                assert!(code(bad).is_err());
            }
            assert_eq!(words("0,0xffffffffffffffff").unwrap(), [0, u64::MAX]);
            for (bad, reason) in [
                ("--pairs=0", "--pairs"),
                ("--samples=257", "--samples"),
                ("--reps=-1", "--reps"),
                ("--mem=1,", "invalid u64"),
                ("--args=1,2,3", "usage"),
            ] {
                assert!(run(&[bad.into()]).unwrap_err().contains(reason));
            }
        }
    }
}
