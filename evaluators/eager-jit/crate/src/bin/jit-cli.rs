// Native CLI for eager-jit, mirroring rust-eager's eager-cli: normal form on stdout,
// `reduce_ms=… evaluator=… interactions=…` on stderr (reduce time excludes arena setup).
// `--no-jit` runs the plain interpreter, so the two tiers A/B on one command line.
// `-file PATH` reads whitespace-separated terms from a file (big unary inputs pass the
// kernel's per-argument limit). `-runs N` repeats the workload with the memo emptied in
// between and reports the last run: compiled code warm, memo cold.
//
//   jit-cli [-budget B] [-tier-up N] [--no-jit] [--jit-stats] [-runs N] [-file PATH] -ternary t0 t1 …

use std::io::Write;

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let mut budget: i64 = 8_000_000_000;
    let mut tier_up: u32 = eager_jit::TIER_UP_CALLS;
    let mut jit = true;
    let mut show_stats = false;
    let mut runs: u32 = 1;
    let mut terms: Vec<Vec<u8>> = Vec::new();
    let mut i = 0;
    while i < args.len() {
        match args[i].as_str() {
            "-budget" => {
                i += 1;
                budget = args[i].parse().unwrap_or(budget);
            }
            "-tier-up" => {
                i += 1;
                tier_up = args[i].parse().unwrap_or(tier_up);
            }
            "-runs" => {
                i += 1;
                runs = args[i].parse().unwrap_or(runs);
            }
            "--no-jit" => jit = false,
            "--jit-stats" => show_stats = true,
            "-file" => {
                i += 1;
                let text = std::fs::read(&args[i]).unwrap_or_else(|e| {
                    eprintln!("jit-cli: {}: {e}", args[i]);
                    std::process::exit(2);
                });
                terms.extend(text.split(|b| b.is_ascii_whitespace()).filter(|t| !t.is_empty()).map(<[u8]>::to_vec));
            }
            "-ternary" => {}
            a => terms.push(a.as_bytes().to_vec()),
        }
        i += 1;
    }
    if terms.is_empty() {
        eprintln!("jit-cli: no ternary terms given");
        std::process::exit(2);
    }
    let evaluator = if jit { "eager-jit-native" } else { "eager-jit-interp" };
    match eager_jit::reduce_fold_timed(&terms, budget, jit, tier_up, runs) {
        Some((nf, ms, interactions, stats)) => {
            println!("{nf}");
            eprintln!("reduce_ms={ms:.3} evaluator={evaluator} interactions={interactions}");
            if show_stats {
                let names = [
                    "compiled",
                    "reoptimized",
                    "entries",
                    "self_loops",
                    "direct_calls",
                    "dynamic_calls",
                    "pic_hits",
                    "memo_hits",
                    "compile_us",
                    "max_nest_skips",
                ];
                let line: Vec<String> = names.iter().zip(stats).map(|(n, v)| format!("{n}={v}")).collect();
                eprintln!("jit {}", line.join(" "));
            }
        }
        None => {
            eprintln!("reduce_ms=NaN evaluator={evaluator} (budget exhausted or loop)");
            std::process::exit(1);
        }
    }
    let _ = std::io::stdout().flush();
}
