//! `disp-boot`: minimal standalone Rust bootstrap & straight-eval audit runner for Disp.
//!
//! Usage:
//!   disp-boot run-file [--raw] [--entry=main] [--allow-all-io] <file.disp> [-- <args...>]
//!   disp-boot test [--raw] <file.disp>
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
    if payload_len + 16 > file_len {
        return None;
    }
    let stub_len = file_len - 16 - payload_len;
    f.seek(SeekFrom::Start(stub_len)).ok()?;
    let mut buf = vec![0u8; payload_len as usize];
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

fn main() {
    if try_run_embedded() {
        return;
    }
    let args: Vec<String> = std::env::args().skip(1).collect();
    if args.is_empty() {
        die("usage: disp-boot <run-file|test|hash|bootstrap|run-dag|pack> ...");
    }
    match args[0].as_str() {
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
        other => die(&format!("unknown subcommand {other:?}")),
    }
}
