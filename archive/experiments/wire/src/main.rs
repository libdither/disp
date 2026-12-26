pub mod superopt;
pub mod wire;

const USAGE: &str = "usage: disp-wire <command> [--threads=N]
  wire-synth [--max-size=1..12] [--budget=N]
  wire-evolve [--gens=N] [--budget=N] [--horizon=N]
  wire-track-b --gen=1..4 [--archive-json=PATH|-]
  wire-evolve-study
  wire-discover [--max-k=3..129] [--unary-size=1..11] [--binary-size=1..10] [--rule-size=2..7 (binary capped at 5)] [--candidate-cap=N] [--bucket-cap=N] [--include-certs]";

fn die(msg: &str) -> ! {
    eprintln!("disp-wire: {msg}");
    std::process::exit(2)
}

fn positive(name: &str, value: &str) -> usize {
    value
        .parse()
        .ok()
        .filter(|&n| n > 0)
        .unwrap_or_else(|| die(&format!("{name} requires a positive integer")))
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.is_empty() {
        die(USAGE);
    }
    let mut threads = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(4);
    let result = match args[0].as_str() {
        "-h" | "--help" | "help" => return println!("{USAGE}"),
        "wire-synth" => {
            let mut max_size = 5usize;
            let mut max_candidates = 100_000u64;
            for a in &args[1..] {
                if let Some(v) = a.strip_prefix("--max-size=") {
                    max_size = v
                        .parse()
                        .ok()
                        .filter(|n| (1..=12).contains(n))
                        .unwrap_or_else(|| die("--max-size must be in 1..=12"));
                } else if let Some(v) = a.strip_prefix("--budget=") {
                    max_candidates = v.parse().unwrap_or_else(|_| die("invalid --budget"));
                } else if let Some(v) = a.strip_prefix("--threads=") {
                    threads = positive("--threads", v);
                } else {
                    die(&format!("wire-synth: unknown arg {a:?}"));
                }
            }
            wire::run_synth_benchmark(max_size, max_candidates, threads)
        }
        "wire-evolve" => {
            let mut generations = 4usize;
            let mut budget = 120usize;
            let mut horizon = 500u64;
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
            wire::run_recursive_evolve(generations, budget, horizon, threads)
        }
        "wire-track-b" => {
            let mut gen = None;
            let mut archive = None;
            for a in &args[1..] {
                match a.split_once('=') {
                    Some(("--gen", v)) if gen.is_none() => {
                        gen = Some(
                            v.parse()
                                .ok()
                                .filter(|n| (1..=4).contains(n))
                                .unwrap_or_else(|| die("--gen must be in 1..=4")),
                        );
                    }
                    Some(("--archive-json", v)) if archive.is_none() => archive = Some(v),
                    Some(("--threads", v)) => threads = positive("--threads", v),
                    _ => die(&format!("wire-track-b: unknown or repeated arg {a:?}")),
                }
            }
            let gen = gen.unwrap_or_else(|| die("wire-track-b requires --gen=1..4"));
            let json = match archive {
                None => "[]".to_owned(),
                Some("-") => std::io::read_to_string(std::io::stdin())
                    .unwrap_or_else(|e| die(&e.to_string())),
                Some(path) => {
                    std::fs::read_to_string(path).unwrap_or_else(|e| die(&format!("{path}: {e}")))
                }
            };
            wire::run_track_b(gen, &json, threads)
        }
        "wire-evolve-study" => {
            for a in &args[1..] {
                if let Some(v) = a.strip_prefix("--threads=") {
                    threads = positive("--threads", v);
                } else {
                    die(&format!("wire-evolve-study: unknown arg {a:?}"));
                }
            }
            wire::run_evolve_study(threads)
        }
        "wire-discover" => {
            let mut cfg = superopt::DiscoverConfig::default();
            for a in &args[1..] {
                if let Some(v) = a.strip_prefix("--threads=") {
                    threads = positive("--threads", v);
                } else if let Some(v) = a.strip_prefix("--max-k=") {
                    cfg.max_k = v
                        .parse()
                        .ok()
                        .filter(|n| (3..=129).contains(n))
                        .unwrap_or_else(|| die("--max-k must be in 3..=129 (wire_evolve.py 131 KiB trace limit)"));
                } else if let Some(v) = a.strip_prefix("--unary-size=") {
                    cfg.unary_max_size = v
                        .parse()
                        .ok()
                        .filter(|n| (1..=11).contains(n))
                        .unwrap_or_else(|| die("--unary-size must be in 1..=11"));
                } else if let Some(v) = a.strip_prefix("--binary-size=") {
                    cfg.binary_max_size = v
                        .parse()
                        .ok()
                        .filter(|n| (1..=10).contains(n))
                        .unwrap_or_else(|| die("--binary-size must be in 1..=10"));
                } else if let Some(v) = a.strip_prefix("--rule-size=") {
                    cfg.rule_max_size = v
                        .parse()
                        .ok()
                        .filter(|n| (2..=7).contains(n))
                        .unwrap_or_else(|| die("--rule-size must be in 2..=7"));
                } else if let Some(v) = a.strip_prefix("--candidate-cap=") {
                    cfg.candidate_cap = v
                        .parse()
                        .ok()
                        .filter(|&n| n > 0)
                        .unwrap_or_else(|| die("--candidate-cap requires a positive integer"));
                } else if let Some(v) = a.strip_prefix("--bucket-cap=") {
                    cfg.bucket_cap = positive("--bucket-cap", v);
                } else if a == "--include-certs" {
                    cfg.include_certs = true;
                } else {
                    die(&format!("wire-discover: unknown arg {a:?}"));
                }
            }
            superopt::run_discover(&cfg, threads)
        }
        other => die(&format!("unknown subcommand {other:?}")),
    };
    match result {
        Ok(out) => println!("{out}"),
        Err(e) => die(&e),
    }
}
