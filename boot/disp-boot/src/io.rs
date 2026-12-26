//! IO for the independent bootstrap runner.
//!
//! Drives Disp algebraic-effect (`Eff`: `Pure(v)` | `Op(pair(eff, op), pair(arg, k))`) programs
//! directly inside the hash-consed [`Arena`].
//!
//! Works across Linux, macOS, and Windows via a capability-guarded [`IoHost`] trait:
//! - [`MemoryIoHost`]: deterministic virtual FS, stdin/stdout/stderr, virtual clock, seeded PRNG.
//! - [`OsIoHost`]: real cross-platform OS filesystem, env, stdio, clock, and randomness.
//! - [`CapabilityGuardedHost`]: root-jailed path sandboxing (POSIX + Windows) & allowlists.
//! - [`RecordingIoHost`] / [`ReplayIoHost`]: deterministic trace recording & offline replay.

use crate::arena::{Arena, Node, LEAF_ID};
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::io::{self, BufRead, Read, Write};
use std::path::{Path, PathBuf};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

/// File metadata returned by [`IoHost::stat`].
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IoFileStat {
    pub size: u64,
    pub is_file: bool,
    pub is_dir: bool,
}

/// Errors raised at the IO host boundary.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum IoError {
    CapabilityDenied { capability: String, target: Option<String> },
    Exit(i32),
    Divergence(String),
    NotFound(String),
    Other(String),
}

impl std::fmt::Display for IoError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            IoError::CapabilityDenied { capability, target: Some(t) } => {
                write!(f, "io: capability denied ({capability} for {t})")
            }
            IoError::CapabilityDenied { capability, target: None } => {
                write!(f, "io: capability denied ({capability})")
            }
            IoError::Exit(code) => write!(f, "io: process exited with code {code}"),
            IoError::Divergence(msg) => write!(f, "io-replay: trace divergence ({msg})"),
            IoError::NotFound(p) => write!(f, "io: not found: {p}"),
            IoError::Other(msg) => write!(f, "io: {msg}"),
        }
    }
}

impl std::error::Error for IoError {}

/// Fine-grained capabilities enforced by [`CapabilityGuardedHost`].
#[derive(Clone, Debug)]
pub struct IoCapabilities {
    pub allow_stdout: bool,
    pub allow_stderr: bool,
    pub allow_stdin: bool,
    pub fs_read_roots: Vec<String>,
    pub fs_write_roots: Vec<String>,
    pub allow_all_read: bool,
    pub allow_all_write: bool,
    pub allow_wall_clock: bool,
    pub allow_monotonic: bool,
    pub allow_sleep: bool,
    pub allow_env_vars: Vec<String>,
    pub allow_all_env: bool,
    pub allow_args: bool,
    pub allow_cwd: bool,
    pub allow_random: bool,
    pub allow_exit: bool,
}

impl IoCapabilities {
    /// Default safe policy: stdio + clocks + exit only (no FS, env, or randomness).
    pub fn default_stdio() -> Self {
        Self {
            allow_stdout: true,
            allow_stderr: true,
            allow_stdin: true,
            fs_read_roots: Vec::new(),
            fs_write_roots: Vec::new(),
            allow_all_read: false,
            allow_all_write: false,
            allow_wall_clock: true,
            allow_monotonic: true,
            allow_sleep: false,
            allow_env_vars: Vec::new(),
            allow_all_env: false,
            allow_args: false,
            allow_cwd: false,
            allow_random: false,
            allow_exit: true,
        }
    }

    /// Permissive policy for trusted local runs.
    pub fn allow_all() -> Self {
        Self {
            allow_stdout: true,
            allow_stderr: true,
            allow_stdin: true,
            fs_read_roots: Vec::new(),
            fs_write_roots: Vec::new(),
            allow_all_read: true,
            allow_all_write: true,
            allow_wall_clock: true,
            allow_monotonic: true,
            allow_sleep: true,
            allow_env_vars: Vec::new(),
            allow_all_env: true,
            allow_args: true,
            allow_cwd: true,
            allow_random: true,
            allow_exit: true,
        }
    }
}

/// Normalize POSIX or Windows paths (`\` -> `/`, `.` and `..` collapsed, Windows drive
/// letters canonicalized as `/C:/...`) so sandbox root checks work identically everywhere.
pub fn normalize_virtual_path(raw: &str) -> String {
    let replaced = raw.replace('\\', "/");
    let bytes = replaced.as_bytes();
    let has_win_drive = bytes.len() >= 2
        && bytes[0].is_ascii_alphabetic()
        && bytes[1] == b':'
        && (bytes.len() == 2 || bytes[2] == b'/');
    let is_abs = replaced.starts_with('/') || has_win_drive;
    let body = if has_win_drive {
        let drive = (bytes[0] as char).to_ascii_uppercase();
        format!("{drive}:{}", &replaced[2..])
    } else {
        replaced
    };
    let mut out: Vec<&str> = Vec::new();
    for part in body.split('/') {
        if part.is_empty() || part == "." {
            continue;
        }
        if part == ".." {
            if let Some(&last) = out.last() {
                if last != ".." {
                    if !(has_win_drive && out.len() == 1) {
                        out.pop();
                    }
                    continue;
                }
            }
            if !is_abs {
                out.push("..");
            }
        } else {
            out.push(part);
        }
    }
    if is_abs {
        format!("/{}", out.join("/"))
    } else {
        out.join("/")
    }
}

/// Check whether `target` stays strictly inside at least one root in `roots`.
pub fn is_path_within_roots(target: &str, roots: &[String]) -> bool {
    let norm_target = normalize_virtual_path(target);
    for r in roots {
        let norm_root = normalize_virtual_path(r);
        let trimmed = norm_root.trim_end_matches('/');
        if trimmed.is_empty() {
            if norm_target.starts_with('/') {
                return true;
            }
            continue;
        }
        if norm_target == trimmed || norm_target.starts_with(&format!("{trimmed}/")) {
            return true;
        }
    }
    false
}

/// Cross-platform IO host trait backing Disp `Eff` execution in Rust.
pub trait IoHost {
    fn platform_name(&self) -> &'static str;

    // Stdio
    fn print(&mut self, text: &str) -> Result<(), IoError>;
    fn eprint(&mut self, text: &str) -> Result<(), IoError>;
    fn write_stdout(&mut self, bytes: &[u8]) -> Result<usize, IoError>;
    fn read_line(&mut self) -> Result<String, IoError>;
    fn read_stdin_all(&mut self) -> Result<String, IoError>;

    // Filesystem
    fn read_file(&mut self, path: &str) -> Result<String, IoError>;
    fn read_bytes(&mut self, path: &str) -> Result<Vec<u8>, IoError> {
        self.read_file(path).map(|s| s.into_bytes())
    }
    fn read_bytes_bounded(&mut self, path: &str, max_bytes: usize) -> Result<Vec<u8>, IoError> {
        let bytes = self.read_bytes(path)?;
        if bytes.len() > max_bytes {
            return Err(IoError::Other("io: file exceeds byte limit".into()));
        }
        Ok(bytes)
    }
    fn write_file(&mut self, path: &str, content: &str) -> Result<(), IoError>;
    fn write_bytes(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        let s = String::from_utf8_lossy(bytes);
        self.write_file(path, &s)
    }
    fn chmod_exec(&mut self, path: &str) -> Result<(), IoError> {
        let _ = path;
        Ok(())
    }
    fn rename(&mut self, src: &str, dst: &str) -> Result<(), IoError> {
        let _ = (src, dst);
        Err(IoError::Other("io: rename not supported on this host".into()))
    }
    fn write_executable(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        let _ = (path, bytes);
        Err(IoError::Other("io: write_executable not supported on this host".into()))
    }
    fn exists(&mut self, path: &str) -> Result<bool, IoError>;
    fn list_dir(&mut self, path: &str) -> Result<Vec<String>, IoError>;
    fn mkdir(&mut self, path: &str) -> Result<(), IoError>;
    fn remove(&mut self, path: &str) -> Result<(), IoError>;
    fn stat(&mut self, path: &str) -> Result<IoFileStat, IoError>;

    // Clock
    fn now_ms(&mut self) -> Result<u64, IoError>;
    fn monotonic_ns(&mut self) -> Result<u64, IoError>;
    fn sleep_ms(&mut self, ms: u64) -> Result<(), IoError>;

    // Environment & Process
    fn get_env(&mut self, key: &str) -> Result<Option<String>, IoError>;
    fn args(&mut self) -> Result<Vec<String>, IoError>;
    fn cwd(&mut self) -> Result<String, IoError>;
    fn exit(&mut self, code: i32) -> Result<(), IoError> {
        Err(IoError::Exit(code))
    }
    fn exec(&mut self, cmd: &str, argv: &[String], stdin: &str) -> Result<(i32, String, String), IoError> {
        let _ = (cmd, argv, stdin);
        Err(IoError::Other("io: Proc.exec not supported on this host".into()))
    }

    // Randomness
    fn random_u64(&mut self) -> Result<u64, IoError>;
}

// ─── Capability-Guarded Wrapper ──────────────────────────────────────────────

pub struct CapabilityGuardedHost<H: IoHost> {
    pub inner: H,
    pub caps: IoCapabilities,
    cwd_hint: String,
}

impl<H: IoHost> CapabilityGuardedHost<H> {
    pub fn new(inner: H, caps: IoCapabilities, cwd_hint: impl Into<String>) -> Self {
        Self { inner, caps, cwd_hint: normalize_virtual_path(&cwd_hint.into()) }
    }

    fn resolve_for_check(&self, path: &str) -> String {
        let norm = normalize_virtual_path(path);
        if norm.starts_with('/') {
            norm
        } else if self.cwd_hint == "/" {
            normalize_virtual_path(&format!("/{norm}"))
        } else {
            normalize_virtual_path(&format!("{}/{norm}", self.cwd_hint))
        }
    }

    fn check_read(&self, path: &str) -> Result<(), IoError> {
        if self.caps.allow_all_read {
            return Ok(());
        }
        let abs = self.resolve_for_check(path);
        if is_path_within_roots(&abs, &self.caps.fs_read_roots) {
            Ok(())
        } else {
            Err(IoError::CapabilityDenied {
                capability: "fs.read".into(),
                target: Some(path.into()),
            })
        }
    }

    fn check_write(&self, path: &str) -> Result<(), IoError> {
        if self.caps.allow_all_write {
            return Ok(());
        }
        let abs = self.resolve_for_check(path);
        if is_path_within_roots(&abs, &self.caps.fs_write_roots) {
            Ok(())
        } else {
            Err(IoError::CapabilityDenied {
                capability: "fs.write".into(),
                target: Some(path.into()),
            })
        }
    }
}

impl<H: IoHost> IoHost for CapabilityGuardedHost<H> {
    fn platform_name(&self) -> &'static str {
        self.inner.platform_name()
    }
    fn print(&mut self, text: &str) -> Result<(), IoError> {
        if !self.caps.allow_stdout {
            return Err(IoError::CapabilityDenied { capability: "stdio.stdout".into(), target: None });
        }
        self.inner.print(text)
    }
    fn eprint(&mut self, text: &str) -> Result<(), IoError> {
        if !self.caps.allow_stderr {
            return Err(IoError::CapabilityDenied { capability: "stdio.stderr".into(), target: None });
        }
        self.inner.eprint(text)
    }
    fn write_stdout(&mut self, bytes: &[u8]) -> Result<usize, IoError> {
        if !self.caps.allow_stdout {
            return Err(IoError::CapabilityDenied { capability: "stdio.stdout".into(), target: None });
        }
        self.inner.write_stdout(bytes)
    }
    fn read_line(&mut self) -> Result<String, IoError> {
        if !self.caps.allow_stdin {
            return Err(IoError::CapabilityDenied { capability: "stdio.stdin".into(), target: None });
        }
        self.inner.read_line()
    }
    fn read_stdin_all(&mut self) -> Result<String, IoError> {
        if !self.caps.allow_stdin {
            return Err(IoError::CapabilityDenied { capability: "stdio.stdin".into(), target: None });
        }
        self.inner.read_stdin_all()
    }
    fn read_file(&mut self, path: &str) -> Result<String, IoError> {
        self.check_read(path)?;
        self.inner.read_file(path)
    }
    fn read_bytes(&mut self, path: &str) -> Result<Vec<u8>, IoError> {
        self.check_read(path)?;
        self.inner.read_bytes(path)
    }
    fn read_bytes_bounded(&mut self, path: &str, max_bytes: usize) -> Result<Vec<u8>, IoError> {
        self.check_read(path)?;
        self.inner.read_bytes_bounded(path, max_bytes)
    }
    fn write_file(&mut self, path: &str, content: &str) -> Result<(), IoError> {
        self.check_write(path)?;
        self.inner.write_file(path, content)
    }
    fn write_bytes(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        self.check_write(path)?;
        self.inner.write_bytes(path, bytes)
    }
    fn chmod_exec(&mut self, path: &str) -> Result<(), IoError> {
        self.check_write(path)?;
        self.inner.chmod_exec(path)
    }
    fn rename(&mut self, src: &str, dst: &str) -> Result<(), IoError> {
        self.check_write(src)?;
        self.check_write(dst)?;
        self.inner.rename(src, dst)
    }
    fn write_executable(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        self.check_write(path)?;
        self.inner.write_executable(path, bytes)
    }
    fn exists(&mut self, path: &str) -> Result<bool, IoError> {
        self.check_read(path)?;
        self.inner.exists(path)
    }
    fn list_dir(&mut self, path: &str) -> Result<Vec<String>, IoError> {
        self.check_read(path)?;
        self.inner.list_dir(path)
    }
    fn mkdir(&mut self, path: &str) -> Result<(), IoError> {
        self.check_write(path)?;
        self.inner.mkdir(path)
    }
    fn remove(&mut self, path: &str) -> Result<(), IoError> {
        self.check_write(path)?;
        self.inner.remove(path)
    }
    fn stat(&mut self, path: &str) -> Result<IoFileStat, IoError> {
        self.check_read(path)?;
        self.inner.stat(path)
    }
    fn now_ms(&mut self) -> Result<u64, IoError> {
        if !self.caps.allow_wall_clock {
            return Err(IoError::CapabilityDenied { capability: "clock.wall".into(), target: None });
        }
        self.inner.now_ms()
    }
    fn monotonic_ns(&mut self) -> Result<u64, IoError> {
        if !self.caps.allow_monotonic {
            return Err(IoError::CapabilityDenied { capability: "clock.monotonic".into(), target: None });
        }
        self.inner.monotonic_ns()
    }
    fn sleep_ms(&mut self, ms: u64) -> Result<(), IoError> {
        if !self.caps.allow_sleep {
            return Err(IoError::CapabilityDenied { capability: "clock.sleep".into(), target: None });
        }
        self.inner.sleep_ms(ms)
    }
    fn get_env(&mut self, key: &str) -> Result<Option<String>, IoError> {
        if !self.caps.allow_all_env && !self.caps.allow_env_vars.iter().any(|k| k == key) {
            return Err(IoError::CapabilityDenied {
                capability: "env.get".into(),
                target: Some(key.into()),
            });
        }
        self.inner.get_env(key)
    }
    fn args(&mut self) -> Result<Vec<String>, IoError> {
        if !self.caps.allow_args {
            return Err(IoError::CapabilityDenied { capability: "env.args".into(), target: None });
        }
        self.inner.args()
    }
    fn cwd(&mut self) -> Result<String, IoError> {
        if !self.caps.allow_cwd {
            return Err(IoError::CapabilityDenied { capability: "env.cwd".into(), target: None });
        }
        self.inner.cwd()
    }
    fn exit(&mut self, code: i32) -> Result<(), IoError> {
        if !self.caps.allow_exit {
            return Err(IoError::CapabilityDenied { capability: "proc.exit".into(), target: None });
        }
        self.inner.exit(code)
    }
    fn exec(&mut self, cmd: &str, argv: &[String], stdin: &str) -> Result<(i32, String, String), IoError> {
        if !self.caps.allow_all_write {
            return Err(IoError::CapabilityDenied { capability: "proc.exec".into(), target: Some(cmd.into()) });
        }
        self.inner.exec(cmd, argv, stdin)
    }
    fn random_u64(&mut self) -> Result<u64, IoError> {
        if !self.caps.allow_random {
            return Err(IoError::CapabilityDenied { capability: "rand".into(), target: None });
        }
        self.inner.random_u64()
    }
}

// ─── Deterministic In-Memory IO Host ─────────────────────────────────────────

pub struct MemoryIoHost {
    pub platform: &'static str,
    pub cwd: String,
    pub args: Vec<String>,
    pub env: BTreeMap<String, String>,
    pub stdin_lines: Vec<String>,
    stdin_cursor: usize,
    pub stdout: Vec<u8>,
    pub stderr: Vec<u8>,
    pub files: BTreeMap<String, String>,
    pub dirs: BTreeSet<String>,
    pub now_ms: u64,
    pub mono_ns: u64,
    rng_state: u64,
}

impl Default for MemoryIoHost {
    fn default() -> Self {
        let mut dirs = BTreeSet::new();
        dirs.insert("/".into());
        Self {
            platform: "memory",
            cwd: "/".into(),
            args: vec!["disp".into()],
            env: BTreeMap::new(),
            stdin_lines: Vec::new(),
            stdin_cursor: 0,
            stdout: Vec::new(),
            stderr: Vec::new(),
            files: BTreeMap::new(),
            dirs,
            now_ms: 1_700_000_000_000,
            mono_ns: 0,
            rng_state: 0x9e37_79b9_7f4a_7c15,
        }
    }
}

impl MemoryIoHost {
    pub fn with_seed(mut self, seed: u64) -> Self {
        self.rng_state = if seed == 0 { 1 } else { seed };
        self
    }

    pub fn stdout_text(&self) -> String {
        String::from_utf8_lossy(&self.stdout).into_owned()
    }

    pub fn stderr_text(&self) -> String {
        String::from_utf8_lossy(&self.stderr).into_owned()
    }

    fn resolve(&self, p: &str) -> String {
        let norm = normalize_virtual_path(p);
        if norm.starts_with('/') {
            norm
        } else if self.cwd == "/" {
            normalize_virtual_path(&format!("/{norm}"))
        } else {
            normalize_virtual_path(&format!("{}/{norm}", self.cwd))
        }
    }

    fn ensure_ancestors(&mut self, dir: &str) {
        self.dirs.insert("/".into());
        let mut cur = String::new();
        for part in dir.split('/').filter(|s| !s.is_empty()) {
            cur.push('/');
            cur.push_str(part);
            self.dirs.insert(cur.clone());
        }
    }

    fn ensure_parents(&mut self, file_path: &str) {
        if let Some(idx) = file_path.rfind('/') {
            if idx > 0 {
                self.ensure_ancestors(&file_path[..idx]);
            }
        }
    }

    fn next_u64(&mut self) -> u64 {
        let mut x = self.rng_state;
        x ^= x >> 12;
        x ^= x << 25;
        x ^= x >> 27;
        self.rng_state = if x == 0 { 1 } else { x };
        x.wrapping_mul(0x2545_f491_4f6c_dd1d)
    }
}

impl IoHost for MemoryIoHost {
    fn platform_name(&self) -> &'static str {
        self.platform
    }
    fn print(&mut self, text: &str) -> Result<(), IoError> {
        self.stdout.extend_from_slice(text.as_bytes());
        self.stdout.push(b'\n');
        Ok(())
    }
    fn eprint(&mut self, text: &str) -> Result<(), IoError> {
        self.stderr.extend_from_slice(text.as_bytes());
        self.stderr.push(b'\n');
        Ok(())
    }
    fn write_stdout(&mut self, bytes: &[u8]) -> Result<usize, IoError> {
        self.stdout.extend_from_slice(bytes);
        Ok(bytes.len())
    }
    fn read_line(&mut self) -> Result<String, IoError> {
        if self.stdin_cursor < self.stdin_lines.len() {
            let s = self.stdin_lines[self.stdin_cursor].clone();
            self.stdin_cursor += 1;
            Ok(s)
        } else {
            Ok(String::new())
        }
    }
    fn read_stdin_all(&mut self) -> Result<String, IoError> {
        let rest = self.stdin_lines[self.stdin_cursor..].join("\n");
        self.stdin_cursor = self.stdin_lines.len();
        Ok(rest)
    }
    fn read_file(&mut self, path: &str) -> Result<String, IoError> {
        let p = self.resolve(path);
        self.files.get(&p).cloned().ok_or_else(|| IoError::NotFound(p))
    }
    fn write_file(&mut self, path: &str, content: &str) -> Result<(), IoError> {
        let p = self.resolve(path);
        self.ensure_parents(&p);
        self.files.insert(p, content.into());
        Ok(())
    }
    fn chmod_exec(&mut self, path: &str) -> Result<(), IoError> {
        let p = self.resolve(path);
        if self.files.contains_key(&p) { Ok(()) } else { Err(IoError::NotFound(p)) }
    }
    fn rename(&mut self, src: &str, dst: &str) -> Result<(), IoError> {
        let ps = self.resolve(src);
        let pd = self.resolve(dst);
        let content = self.files.remove(&ps).ok_or_else(|| IoError::NotFound(ps))?;
        self.ensure_parents(&pd);
        self.files.insert(pd, content);
        Ok(())
    }
    fn write_executable(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        let p = self.resolve(path);
        self.ensure_parents(&p);
        self.files.insert(p, format!("<binary:{} bytes>", bytes.len()));
        Ok(())
    }
    fn exists(&mut self, path: &str) -> Result<bool, IoError> {
        let p = self.resolve(path);
        Ok(self.files.contains_key(&p) || self.dirs.contains(&p))
    }
    fn list_dir(&mut self, path: &str) -> Result<Vec<String>, IoError> {
        let p = self.resolve(path);
        if !self.dirs.contains(&p) {
            return Err(IoError::NotFound(p));
        }
        let prefix = if p == "/" { "/".to_string() } else { format!("{p}/") };
        let mut names = BTreeSet::new();
        for k in self.files.keys().chain(self.dirs.iter()) {
            if let Some(rest) = k.strip_prefix(&prefix) {
                if !rest.is_empty() && !rest.contains('/') {
                    names.insert(rest.to_string());
                }
            }
        }
        Ok(names.into_iter().collect())
    }
    fn mkdir(&mut self, path: &str) -> Result<(), IoError> {
        let p = self.resolve(path);
        self.ensure_ancestors(&p);
        Ok(())
    }
    fn remove(&mut self, path: &str) -> Result<(), IoError> {
        let p = self.resolve(path);
        self.files.remove(&p);
        self.dirs.remove(&p);
        Ok(())
    }
    fn stat(&mut self, path: &str) -> Result<IoFileStat, IoError> {
        let p = self.resolve(path);
        if let Some(f) = self.files.get(&p) {
            Ok(IoFileStat { size: f.len() as u64, is_file: true, is_dir: false })
        } else if self.dirs.contains(&p) {
            Ok(IoFileStat { size: 0, is_file: false, is_dir: true })
        } else {
            Err(IoError::NotFound(p))
        }
    }
    fn now_ms(&mut self) -> Result<u64, IoError> {
        Ok(self.now_ms)
    }
    fn monotonic_ns(&mut self) -> Result<u64, IoError> {
        self.mono_ns = self.mono_ns.wrapping_add(1_000);
        Ok(self.mono_ns)
    }
    fn sleep_ms(&mut self, ms: u64) -> Result<(), IoError> {
        self.now_ms = self.now_ms.saturating_add(ms);
        self.mono_ns = self.mono_ns.saturating_add(ms.saturating_mul(1_000_000));
        Ok(())
    }
    fn get_env(&mut self, key: &str) -> Result<Option<String>, IoError> {
        Ok(self.env.get(key).cloned())
    }
    fn args(&mut self) -> Result<Vec<String>, IoError> {
        Ok(self.args.clone())
    }
    fn cwd(&mut self) -> Result<String, IoError> {
        Ok(self.cwd.clone())
    }
    fn random_u64(&mut self) -> Result<u64, IoError> {
        Ok(self.next_u64())
    }
}

// ─── Cross-Platform Native OS Host (Linux / macOS / Windows) ─────────────────

pub struct OsIoHost {
    cwd: PathBuf,
    args: Vec<String>,
    start: Instant,
    rng_state: u64,
    /// Optional buffered stdin/stdout capture when embedded in tests/N-API.
    stdin_lines: Option<Vec<String>>,
    stdin_cursor: usize,
    pub captured_stdout: Option<Vec<u8>>,
    pub captured_stderr: Option<Vec<u8>>,
}

impl OsIoHost {
    pub fn new(cwd: Option<PathBuf>, capture_stdio: bool, stdin_lines: Option<Vec<String>>) -> Self {
        Self::new_with_args(cwd, std::env::args().collect(), capture_stdio, stdin_lines)
    }

    pub fn new_with_args(
        cwd: Option<PathBuf>,
        args: Vec<String>,
        capture_stdio: bool,
        stdin_lines: Option<Vec<String>>,
    ) -> Self {
        let cwd = cwd.unwrap_or_else(|| std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")));
        let seed = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_nanos() as u64)
            .unwrap_or(0x517c_c1b7_2722_0a95)
            ^ (std::process::id() as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15);
        Self {
            cwd,
            args,
            start: Instant::now(),
            rng_state: if seed == 0 { 1 } else { seed },
            stdin_lines,
            stdin_cursor: 0,
            captured_stdout: if capture_stdio { Some(Vec::new()) } else { None },
            captured_stderr: if capture_stdio { Some(Vec::new()) } else { None },
        }
    }

    fn abs_path(&self, p: &str) -> PathBuf {
        let path = Path::new(p);
        if path.is_absolute() { path.to_path_buf() } else { self.cwd.join(path) }
    }
}

impl IoHost for OsIoHost {
    fn platform_name(&self) -> &'static str {
        if cfg!(target_os = "macos") {
            "darwin"
        } else if cfg!(target_os = "windows") {
            "win32"
        } else {
            "linux"
        }
    }
    fn print(&mut self, text: &str) -> Result<(), IoError> {
        if let Some(buf) = self.captured_stdout.as_mut() {
            buf.extend_from_slice(text.as_bytes());
            buf.push(b'\n');
            Ok(())
        } else {
            let mut out = io::stdout().lock();
            writeln!(out, "{text}").map_err(|e| IoError::Other(e.to_string()))
        }
    }
    fn eprint(&mut self, text: &str) -> Result<(), IoError> {
        if let Some(buf) = self.captured_stderr.as_mut() {
            buf.extend_from_slice(text.as_bytes());
            buf.push(b'\n');
            Ok(())
        } else {
            let mut err = io::stderr().lock();
            writeln!(err, "{text}").map_err(|e| IoError::Other(e.to_string()))
        }
    }
    fn write_stdout(&mut self, bytes: &[u8]) -> Result<usize, IoError> {
        if let Some(buf) = self.captured_stdout.as_mut() {
            buf.extend_from_slice(bytes);
            Ok(bytes.len())
        } else {
            let mut out = io::stdout().lock();
            out.write_all(bytes).map_err(|e| IoError::Other(e.to_string()))?;
            Ok(bytes.len())
        }
    }
    fn read_line(&mut self) -> Result<String, IoError> {
        if let Some(lines) = self.stdin_lines.as_ref() {
            if self.stdin_cursor < lines.len() {
                let s = lines[self.stdin_cursor].clone();
                self.stdin_cursor += 1;
                return Ok(s);
            }
            return Ok(String::new());
        }
        let mut line = String::new();
        io::stdin().lock().read_line(&mut line).map_err(|e| IoError::Other(e.to_string()))?;
        while line.ends_with('\n') || line.ends_with('\r') {
            line.pop();
        }
        Ok(line)
    }
    fn read_stdin_all(&mut self) -> Result<String, IoError> {
        if let Some(lines) = self.stdin_lines.as_ref() {
            let rest = lines[self.stdin_cursor..].join("\n");
            self.stdin_cursor = lines.len();
            return Ok(rest);
        }
        let mut s = String::new();
        io::stdin().lock().read_to_string(&mut s).map_err(|e| IoError::Other(e.to_string()))?;
        Ok(s)
    }
    fn read_file(&mut self, path: &str) -> Result<String, IoError> {
        fs::read_to_string(self.abs_path(path)).map_err(|e| IoError::Other(e.to_string()))
    }
    fn read_bytes(&mut self, path: &str) -> Result<Vec<u8>, IoError> {
        fs::read(self.abs_path(path)).map_err(|e| IoError::Other(e.to_string()))
    }
    fn read_bytes_bounded(&mut self, path: &str, max_bytes: usize) -> Result<Vec<u8>, IoError> {
        let f = fs::File::open(self.abs_path(path)).map_err(|e| IoError::Other(e.to_string()))?;
        let meta = f.metadata().map_err(|e| IoError::Other(e.to_string()))?;
        if meta.len() > max_bytes as u64 {
            return Err(IoError::Other("io: file exceeds byte limit".into()));
        }
        let mut buf = Vec::with_capacity(meta.len() as usize);
        f.take(max_bytes as u64 + 1)
            .read_to_end(&mut buf)
            .map_err(|e| IoError::Other(e.to_string()))?;
        if buf.len() > max_bytes {
            return Err(IoError::Other("io: file exceeds byte limit".into()));
        }
        Ok(buf)
    }
    fn write_file(&mut self, path: &str, content: &str) -> Result<(), IoError> {
        let p = self.abs_path(path);
        if let Some(parent) = p.parent() {
            fs::create_dir_all(parent).map_err(|e| IoError::Other(e.to_string()))?;
        }
        fs::write(p, content).map_err(|e| IoError::Other(e.to_string()))
    }
    fn write_bytes(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        let p = self.abs_path(path);
        if let Some(parent) = p.parent() {
            fs::create_dir_all(parent).map_err(|e| IoError::Other(e.to_string()))?;
        }
        fs::write(p, bytes).map_err(|e| IoError::Other(e.to_string()))
    }
    fn chmod_exec(&mut self, path: &str) -> Result<(), IoError> {
        let p = self.abs_path(path);
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            fs::set_permissions(&p, fs::Permissions::from_mode(0o755))
                .map_err(|e| IoError::Other(e.to_string()))?;
        }
        let _ = p;
        Ok(())
    }
    fn rename(&mut self, src: &str, dst: &str) -> Result<(), IoError> {
        let ps = self.abs_path(src);
        let pd = self.abs_path(dst);
        if let Some(parent) = pd.parent() {
            fs::create_dir_all(parent).map_err(|e| IoError::Other(e.to_string()))?;
        }
        fs::rename(ps, pd).map_err(|e| IoError::Other(e.to_string()))
    }
    fn write_executable(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        let p = self.abs_path(path);
        if let Some(parent) = p.parent() {
            fs::create_dir_all(parent).map_err(|e| IoError::Other(e.to_string()))?;
        }
        fs::write(&p, bytes).map_err(|e| IoError::Other(e.to_string()))?;
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            let _ = fs::set_permissions(&p, fs::Permissions::from_mode(0o755));
        }
        Ok(())
    }
    fn exists(&mut self, path: &str) -> Result<bool, IoError> {
        Ok(self.abs_path(path).exists())
    }
    fn list_dir(&mut self, path: &str) -> Result<Vec<String>, IoError> {
        let mut out = Vec::new();
        for entry in fs::read_dir(self.abs_path(path)).map_err(|e| IoError::Other(e.to_string()))? {
            let e = entry.map_err(|e| IoError::Other(e.to_string()))?;
            out.push(e.file_name().to_string_lossy().into_owned());
        }
        out.sort();
        Ok(out)
    }
    fn mkdir(&mut self, path: &str) -> Result<(), IoError> {
        fs::create_dir_all(self.abs_path(path)).map_err(|e| IoError::Other(e.to_string()))
    }
    fn remove(&mut self, path: &str) -> Result<(), IoError> {
        let p = self.abs_path(path);
        if p.is_dir() {
            fs::remove_dir_all(p).map_err(|e| IoError::Other(e.to_string()))
        } else {
            fs::remove_file(p).map_err(|e| IoError::Other(e.to_string()))
        }
    }
    fn stat(&mut self, path: &str) -> Result<IoFileStat, IoError> {
        let md = fs::metadata(self.abs_path(path)).map_err(|e| IoError::Other(e.to_string()))?;
        Ok(IoFileStat { size: md.len(), is_file: md.is_file(), is_dir: md.is_dir() })
    }
    fn now_ms(&mut self) -> Result<u64, IoError> {
        Ok(SystemTime::now().duration_since(UNIX_EPOCH).map(|d| d.as_millis() as u64).unwrap_or(0))
    }
    fn monotonic_ns(&mut self) -> Result<u64, IoError> {
        Ok(self.start.elapsed().as_nanos() as u64)
    }
    fn sleep_ms(&mut self, ms: u64) -> Result<(), IoError> {
        std::thread::sleep(Duration::from_millis(ms));
        Ok(())
    }
    fn get_env(&mut self, key: &str) -> Result<Option<String>, IoError> {
        Ok(std::env::var(key).ok())
    }
    fn args(&mut self) -> Result<Vec<String>, IoError> {
        Ok(self.args.clone())
    }
    fn cwd(&mut self) -> Result<String, IoError> {
        Ok(self.cwd.to_string_lossy().into_owned())
    }
    fn exec(&mut self, cmd: &str, argv: &[String], stdin_str: &str) -> Result<(i32, String, String), IoError> {
        use std::process::{Command, Stdio};
        let mut child = Command::new(cmd)
            .args(argv)
            .current_dir(&self.cwd)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .map_err(|e| IoError::Other(format!("exec {cmd}: {e}")))?;
        if !stdin_str.is_empty() {
            if let Some(mut sin) = child.stdin.take() {
                let _ = sin.write_all(stdin_str.as_bytes());
            }
        }
        let out = child.wait_with_output().map_err(|e| IoError::Other(format!("wait {cmd}: {e}")))?;
        let code = out.status.code().unwrap_or(1);
        let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
        let stderr = String::from_utf8_lossy(&out.stderr).into_owned();
        Ok((code, stdout, stderr))
    }
    fn random_u64(&mut self) -> Result<u64, IoError> {
        // SplitMix64 stepped with monotonic jitter (no external rand crate required).
        let mut z = self.rng_state.wrapping_add(0x9e37_79b9_7f4a_7c15) ^ self.start.elapsed().as_nanos() as u64;
        self.rng_state = z;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        Ok(z ^ (z >> 31))
    }
}

// ─── Deterministic Record & Replay Trace Wrappers ────────────────────────────

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct IoTraceRecord {
    pub op: String,
    pub arg: String,
    pub response: String,
}

pub struct RecordingIoHost<H: IoHost> {
    pub inner: H,
    pub trace: Vec<IoTraceRecord>,
}

impl<H: IoHost> RecordingIoHost<H> {
    pub fn new(inner: H) -> Self {
        Self { inner, trace: Vec::new() }
    }
    fn push(&mut self, op: &str, arg: impl Into<String>, response: impl Into<String>) {
        self.trace.push(IoTraceRecord { op: op.into(), arg: arg.into(), response: response.into() });
    }
}

impl<H: IoHost> IoHost for RecordingIoHost<H> {
    fn platform_name(&self) -> &'static str { self.inner.platform_name() }
    fn print(&mut self, text: &str) -> Result<(), IoError> {
        self.inner.print(text)?;
        self.push("IO/print", text, "");
        Ok(())
    }
    fn eprint(&mut self, text: &str) -> Result<(), IoError> {
        self.inner.eprint(text)?;
        self.push("IO/eprint", text, "");
        Ok(())
    }
    fn write_stdout(&mut self, bytes: &[u8]) -> Result<usize, IoError> {
        let n = self.inner.write_stdout(bytes)?;
        self.push("IO/write_stdout", String::from_utf8_lossy(bytes), n.to_string());
        Ok(n)
    }
    fn read_line(&mut self) -> Result<String, IoError> {
        let s = self.inner.read_line()?;
        self.push("IO/read_line", "", &s);
        Ok(s)
    }
    fn read_stdin_all(&mut self) -> Result<String, IoError> {
        let s = self.inner.read_stdin_all()?;
        self.push("IO/read_all", "", &s);
        Ok(s)
    }
    fn read_file(&mut self, path: &str) -> Result<String, IoError> {
        let s = self.inner.read_file(path)?;
        self.push("FS/read_file", path, &s);
        Ok(s)
    }
    fn write_file(&mut self, path: &str, content: &str) -> Result<(), IoError> {
        self.inner.write_file(path, content)?;
        self.push("FS/write_file", format!("{path}\0{content}"), "");
        Ok(())
    }
    fn write_bytes(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        self.inner.write_bytes(path, bytes)?;
        self.push("FS/write_file", format!("{path}\0{}", String::from_utf8_lossy(bytes)), "");
        Ok(())
    }
    fn chmod_exec(&mut self, path: &str) -> Result<(), IoError> {
        self.inner.chmod_exec(path)?;
        self.push("FS/chmod_exec", path, "");
        Ok(())
    }
    fn rename(&mut self, src: &str, dst: &str) -> Result<(), IoError> {
        self.inner.rename(src, dst)?;
        self.push("FS/rename", format!("{src}\0{dst}"), "");
        Ok(())
    }
    fn write_executable(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        self.inner.write_executable(path, bytes)?;
        self.push("Runtime/pack_bin", format!("{path}\0{}", bytes.len()), "");
        Ok(())
    }
    fn exists(&mut self, path: &str) -> Result<bool, IoError> {
        let b = self.inner.exists(path)?;
        self.push("FS/exists", path, if b { "1" } else { "0" });
        Ok(b)
    }
    fn list_dir(&mut self, path: &str) -> Result<Vec<String>, IoError> {
        let xs = self.inner.list_dir(path)?;
        self.push("FS/list_dir", path, xs.join("\0"));
        Ok(xs)
    }
    fn mkdir(&mut self, path: &str) -> Result<(), IoError> {
        self.inner.mkdir(path)?;
        self.push("FS/mkdir", path, "");
        Ok(())
    }
    fn remove(&mut self, path: &str) -> Result<(), IoError> {
        self.inner.remove(path)?;
        self.push("FS/remove", path, "");
        Ok(())
    }
    fn stat(&mut self, path: &str) -> Result<IoFileStat, IoError> {
        let st = self.inner.stat(path)?;
        self.push("FS/stat", path, format!("{}:{}:{}", st.size, st.is_file as u8, st.is_dir as u8));
        Ok(st)
    }
    fn now_ms(&mut self) -> Result<u64, IoError> {
        let v = self.inner.now_ms()?;
        self.push("Clock/now_ms", "", v.to_string());
        Ok(v)
    }
    fn monotonic_ns(&mut self) -> Result<u64, IoError> {
        let v = self.inner.monotonic_ns()?;
        self.push("Clock/monotonic_ns", "", v.to_string());
        Ok(v)
    }
    fn sleep_ms(&mut self, ms: u64) -> Result<(), IoError> {
        self.inner.sleep_ms(ms)?;
        self.push("Clock/sleep_ms", ms.to_string(), "");
        Ok(())
    }
    fn get_env(&mut self, key: &str) -> Result<Option<String>, IoError> {
        let v = self.inner.get_env(key)?;
        self.push("Env/get", key, match &v { Some(s) => format!("S:{s}"), None => "N".into() });
        Ok(v)
    }
    fn args(&mut self) -> Result<Vec<String>, IoError> {
        let xs = self.inner.args()?;
        self.push("Env/args", "", xs.join("\0"));
        Ok(xs)
    }
    fn cwd(&mut self) -> Result<String, IoError> {
        let s = self.inner.cwd()?;
        self.push("Env/cwd", "", &s);
        Ok(s)
    }
    fn exit(&mut self, code: i32) -> Result<(), IoError> {
        self.push("Proc/exit", code.to_string(), "");
        Err(IoError::Exit(code))
    }
    fn random_u64(&mut self) -> Result<u64, IoError> {
        let v = self.inner.random_u64()?;
        self.push("Rand/u64", "", v.to_string());
        Ok(v)
    }
}

pub struct ReplayIoHost {
    platform: &'static str,
    trace: Vec<IoTraceRecord>,
    cursor: usize,
    pub stdout: Vec<u8>,
    pub stderr: Vec<u8>,
}

impl ReplayIoHost {
    pub fn new(trace: Vec<IoTraceRecord>, platform: &'static str) -> Self {
        Self { platform, trace, cursor: 0, stdout: Vec::new(), stderr: Vec::new() }
    }
    pub fn remaining(&self) -> usize {
        self.trace.len().saturating_sub(self.cursor)
    }
    fn expect(&mut self, op: &str, arg: &str) -> Result<String, IoError> {
        let rec = self.trace.get(self.cursor).ok_or_else(|| {
            IoError::Divergence(format!("unexpected op {op} after end of trace"))
        })?;
        if rec.op != op || rec.arg != arg {
            return Err(IoError::Divergence(format!(
                "step {}: expected ({}, {:?}), got ({}, {:?})",
                self.cursor, rec.op, rec.arg, op, arg
            )));
        }
        let resp = rec.response.clone();
        self.cursor += 1;
        Ok(resp)
    }
}

impl IoHost for ReplayIoHost {
    fn platform_name(&self) -> &'static str { self.platform }
    fn print(&mut self, text: &str) -> Result<(), IoError> {
        self.expect("IO/print", text)?;
        self.stdout.extend_from_slice(text.as_bytes());
        self.stdout.push(b'\n');
        Ok(())
    }
    fn eprint(&mut self, text: &str) -> Result<(), IoError> {
        self.expect("IO/eprint", text)?;
        self.stderr.extend_from_slice(text.as_bytes());
        self.stderr.push(b'\n');
        Ok(())
    }
    fn write_stdout(&mut self, bytes: &[u8]) -> Result<usize, IoError> {
        let r = self.expect("IO/write_stdout", &String::from_utf8_lossy(bytes))?;
        self.stdout.extend_from_slice(bytes);
        Ok(r.parse().unwrap_or(bytes.len()))
    }
    fn read_line(&mut self) -> Result<String, IoError> { self.expect("IO/read_line", "") }
    fn read_stdin_all(&mut self) -> Result<String, IoError> { self.expect("IO/read_all", "") }
    fn read_file(&mut self, path: &str) -> Result<String, IoError> { self.expect("FS/read_file", path) }
    fn write_file(&mut self, path: &str, content: &str) -> Result<(), IoError> {
        self.expect("FS/write_file", &format!("{path}\0{content}"))?;
        Ok(())
    }
    fn write_executable(&mut self, path: &str, bytes: &[u8]) -> Result<(), IoError> {
        self.expect("Runtime/pack_bin", &format!("{path}\0{}", bytes.len()))?;
        Ok(())
    }
    fn exists(&mut self, path: &str) -> Result<bool, IoError> {
        Ok(self.expect("FS/exists", path)? == "1")
    }
    fn list_dir(&mut self, path: &str) -> Result<Vec<String>, IoError> {
        let r = self.expect("FS/list_dir", path)?;
        Ok(if r.is_empty() { Vec::new() } else { r.split('\0').map(String::from).collect() })
    }
    fn mkdir(&mut self, path: &str) -> Result<(), IoError> { self.expect("FS/mkdir", path)?; Ok(()) }
    fn remove(&mut self, path: &str) -> Result<(), IoError> { self.expect("FS/remove", path)?; Ok(()) }
    fn stat(&mut self, path: &str) -> Result<IoFileStat, IoError> {
        let r = self.expect("FS/stat", path)?;
        let parts: Vec<&str> = r.split(':').collect();
        Ok(IoFileStat {
            size: parts.first().and_then(|s| s.parse().ok()).unwrap_or(0),
            is_file: parts.get(1) == Some(&"1"),
            is_dir: parts.get(2) == Some(&"1"),
        })
    }
    fn now_ms(&mut self) -> Result<u64, IoError> {
        Ok(self.expect("Clock/now_ms", "")?.parse().unwrap_or(0))
    }
    fn monotonic_ns(&mut self) -> Result<u64, IoError> {
        Ok(self.expect("Clock/monotonic_ns", "")?.parse().unwrap_or(0))
    }
    fn sleep_ms(&mut self, ms: u64) -> Result<(), IoError> {
        self.expect("Clock/sleep_ms", &ms.to_string())?;
        Ok(())
    }
    fn get_env(&mut self, key: &str) -> Result<Option<String>, IoError> {
        let r = self.expect("Env/get", key)?;
        Ok(r.strip_prefix("S:").map(String::from))
    }
    fn args(&mut self) -> Result<Vec<String>, IoError> {
        let r = self.expect("Env/args", "")?;
        Ok(if r.is_empty() { Vec::new() } else { r.split('\0').map(String::from).collect() })
    }
    fn cwd(&mut self) -> Result<String, IoError> { self.expect("Env/cwd", "") }
    fn exit(&mut self, code: i32) -> Result<(), IoError> {
        self.expect("Proc/exit", &code.to_string())?;
        Err(IoError::Exit(code))
    }
    fn random_u64(&mut self) -> Result<u64, IoError> {
        Ok(self.expect("Rand/u64", "")?.parse().unwrap_or(0))
    }
}

// ─── Native Arena Disp-Tree Codec & Eff Executor ─────────────────────────────

/// Outcome of executing a Disp `Eff` tree directly inside Rust's [`Arena`].
#[derive(Clone, Debug)]
pub struct DispIoExecResult {
    pub performed: u64,
    pub exit_tree: u32,
    pub exit_code: i32,
}

impl Arena {
    /// Encode a canonical Disp unary `Nat` (`0 = leaf`, `succ(n) = fork(leaf, n)`).
    pub(crate) fn encode_disp_nat(&mut self, n: u64) -> u32 {
        if n > 1_000_000 {
            return self.encode_disp_string(&n.to_string());
        }
        let mut cur = LEAF_ID;
        for _ in 0..n {
            cur = self.fork(LEAF_ID, cur);
        }
        cur
    }

    /// Decode a Disp `Nat` (or decimal string fallback for large ints).
    pub(crate) fn decode_disp_nat(&self, t: u32) -> u64 {
        let mut cur = t;
        let mut n = 0u64;
        for _ in 0..1_000_000 {
            match self.node(cur) {
                Node::Leaf => return n,
                Node::Fork(l, r) if l == LEAF_ID => {
                    n += 1;
                    cur = r;
                }
                _ => {
                    if let Some(s) = self.decode_disp_string(t) {
                        if let Ok(parsed) = s.parse::<u64>() {
                            return parsed;
                        }
                    }
                    return n;
                }
            }
        }
        n
    }

    /// Encode a UTF-8 string as a Disp list of codepoint Nats.
    pub(crate) fn encode_disp_string(&mut self, s: &str) -> u32 {
        if s.is_ascii() {
            return self.encode_disp_bytes(s.as_bytes());
        }
        let codes: Vec<u32> = s.chars().map(|c| c as u32).collect();
        let mut cur = LEAF_ID;
        for &cp in codes.iter().rev() {
            let nat = self.encode_disp_nat(cp as u64);
            cur = self.fork(nat, cur);
        }
        cur
    }

    /// Encode raw bytes (`0..=255`) as a Disp `List(Nat)` (matching `elf64.disp:LBL_IO_ENCODE_STR`).
    pub(crate) fn encode_disp_bytes(&mut self, bytes: &[u8]) -> u32 {
        if bytes.is_empty() {
            return LEAF_ID;
        }
        let mut nats = [LEAF_ID; 256];
        let mut n = LEAF_ID;
        for slot in &mut nats[1..] {
            n = self.fork(LEAF_ID, n);
            *slot = n;
        }
        let mut cur = LEAF_ID;
        for &b in bytes.iter().rev() {
            cur = self.fork(nats[b as usize], cur);
        }
        cur
    }

    /// Two-pass validated ELF DAG loader shared by `Runtime/load_elf_dag` and `Runtime/load_elf_dag_sha`.
    fn load_validated_elf_dag(
        &mut self,
        bytes: &[u8],
        root_id: u64,
        want_k: Option<u64>,
    ) -> Result<u32, &'static str> {
        const PACK_MAX_WORDS: u64 = 8 << 20;
        if root_id == 0 || bytes.len() % 8 != 0 {
            return Err("bad dag size or root_id");
        }
        let k_words = (bytes.len() / 8) as u64;
        if k_words > PACK_MAX_WORDS {
            return Err("dag exceeds max words");
        }
        if let Some(wk) = want_k {
            if wk > PACK_MAX_WORDS || k_words != wk {
                return Err("dag word count mismatch");
            }
        }
        if root_id >= 3 + k_words {
            return Err("dag root_id out of bounds");
        }
        let k_usize = k_words as usize;
        let mut words = Vec::with_capacity(k_usize);
        for (i, chunk) in bytes.chunks_exact(8).enumerate() {
            let w = u64::from_le_bytes(chunk.try_into().unwrap());
            let tag = w & 3;
            let lim = (3 + i) as u64;
            match tag {
                1 => {
                    let c = w >> 2;
                    if c == 0 || c >= lim {
                        return Err("dag stem child out of bounds");
                    }
                }
                2 => {
                    let l = (w >> 2) & ((1u64 << 31) - 1);
                    let r = w >> 33;
                    if l == 0 || l >= lim || r == 0 || r >= lim {
                        return Err("dag fork child out of bounds");
                    }
                }
                _ => return Err("dag invalid node tag"),
            }
            words.push(w);
        }
        let mut map = vec![0u32; 3 + k_usize];
        map[1] = LEAF_ID;
        map[2] = self.stem(LEAF_ID);
        for (i, w) in words.into_iter().enumerate() {
            let h = if (w & 3) == 1 {
                let c = map[(w >> 2) as usize];
                self.stem(c)
            } else {
                let l = map[((w >> 2) & ((1u64 << 31) - 1)) as usize];
                let r = map[(w >> 33) as usize];
                self.fork(l, r)
            };
            map[3 + i] = h;
        }
        Ok(map[root_id as usize])
    }

    /// Decode a Disp string tree (cons-list of codepoint Nats) back into a Rust `String`.
    pub(crate) fn decode_disp_string(&self, t: u32) -> Option<String> {
        let mut cur = t;
        let mut out = String::new();
        for _ in 0..4_000_000 {
            match self.node(cur) {
                Node::Leaf => return Some(out),
                Node::Fork(head, tail) => {
                    // Decode codepoint nat strictly
                    let mut cp = 0u32;
                    let mut nc = head;
                    loop {
                        match self.node(nc) {
                            Node::Leaf => break,
                            Node::Fork(l, r) if l == LEAF_ID => {
                                cp = cp.checked_add(1)?;
                                if cp > 0x10_FFFF {
                                    return None;
                                }
                                nc = r;
                            }
                            _ => return None,
                        }
                    }
                    out.push(char::from_u32(cp)?);
                    cur = tail;
                }
                _ => return None,
            }
        }
        None
    }

    /// Decode a Disp byte/string list into raw bytes: if every element is a Nat in `0..=255`
    /// returns raw bytes (preserving binary ELF64 / `.wasm` payloads cleanly), otherwise falls
    /// back to UTF-8 encoding of Unicode codepoints.
    pub(crate) fn decode_disp_bytes(&self, t: u32) -> Option<Vec<u8>> {
        let mut cur = t;
        let mut raw = Vec::new();
        let mut all_bytes = true;
        for _ in 0..8_000_000 {
            match self.node(cur) {
                Node::Leaf => return Some(if all_bytes { raw } else { self.decode_disp_string(t)?.into_bytes() }),
                Node::Fork(head, tail) => {
                    let mut cp = 0u32;
                    let mut nc = head;
                    loop {
                        match self.node(nc) {
                            Node::Leaf => break,
                            Node::Fork(l, r) if l == LEAF_ID => {
                                cp = cp.checked_add(1)?;
                                if cp > 0x10_FFFF {
                                    return None;
                                }
                                nc = r;
                            }
                            _ => return None,
                        }
                    }
                    if cp > 255 {
                        all_bytes = false;
                        break;
                    }
                    raw.push(cp as u8);
                    cur = tail;
                }
                _ => return None,
            }
        }
        if !all_bytes {
            return Some(self.decode_disp_string(t)?.into_bytes());
        }
        None
    }

    pub(crate) fn encode_disp_list(&mut self, items: &[u32]) -> u32 {
        let mut cur = LEAF_ID;
        for &it in items.iter().rev() {
            cur = self.fork(it, cur);
        }
        cur
    }

    fn encode_disp_bool(&mut self, b: bool) -> u32 {
        if b { LEAF_ID } else { self.stem(LEAF_ID) }
    }

    fn encode_disp_ok(&mut self, v: u32) -> u32 {
        let tag = self.encode_disp_string("Ok");
        self.fork(tag, v)
    }

    fn encode_disp_err(&mut self, msg: &str) -> u32 {
        let tag = self.encode_disp_string("Err");
        let m = self.encode_disp_string(msg);
        self.fork(tag, m)
    }

    /// Execute a Disp `Eff` computation tree (`Pure(v)` | `Op(pair(eff, op), pair(arg, k))`)
    /// directly inside Rust's `Arena` against any [`IoHost`].
    pub fn exec_disp_io<H: IoHost>(
        &mut self,
        root: u32,
        host: &mut H,
        max_ops: u64,
        step_budget: i64,
    ) -> Result<DispIoExecResult, IoError> {
        const DEFAULT_GC_HEADROOM: u32 = 2_000_000;
        let headroom = std::env::var("DISP_ELF_GC_THRESHOLD")
            .ok()
            .and_then(|s| s.parse::<u32>().ok())
            .filter(|&n| n >= 1024)
            .unwrap_or(DEFAULT_GC_HEADROOM);
        self.exec_disp_io_with_gc(root, host, max_ops, step_budget, headroom)
    }

    pub(crate) fn exec_disp_io_with_gc<H: IoHost>(
        &mut self,
        root: u32,
        host: &mut H,
        max_ops: u64,
        step_budget: i64,
        min_gc_headroom: u32,
    ) -> Result<DispIoExecResult, IoError> {
        let saved_free = if self.has_open_scopes() {
            Vec::new()
        } else {
            self.take_free_list()
        };
        let res = self.exec_disp_io_inner(root, host, max_ops, step_budget, min_gc_headroom);
        self.restore_free_list(saved_free);
        res
    }

    fn exec_disp_io_inner<H: IoHost>(
        &mut self,
        root: u32,
        host: &mut H,
        max_ops: u64,
        step_budget: i64,
        min_gc_headroom: u32,
    ) -> Result<DispIoExecResult, IoError> {
        const MAX_GC_HEADROOM: u32 = 8_000_000;
        const PACK_MAX_WORDS: u64 = 8 << 20;
        const MAX_REGION_FILE_BYTES: usize = 128 << 20;
        const MAX_READ_SHA_BYTES: usize = 64 << 20;

        let mut str_pure = self.encode_disp_string("Pure");
        let mut str_op = self.encode_disp_string("Op");
        let mut unit = self.fork(LEAF_ID, LEAF_ID);
        let mut acc_label = {
            let lbl = self.encode_disp_string("label");
            self.fork(lbl, LEAF_ID)
        };
        let perm_watermark = self.node_count();
        let max_headroom = MAX_GC_HEADROOM.max(min_gc_headroom);
        let mut gc_threshold = perm_watermark.saturating_add(min_gc_headroom);

        let mut cur = root;
        let mut performed = 0u64;
        let mut budget = step_budget;

        loop {
            if min_gc_headroom > 0 && self.node_count() >= gc_threshold {
                let mut roots = [cur, str_pure, str_op, unit, acc_label];
                self.gc_compact(perm_watermark, &mut roots);
                cur = roots[0];
                str_pure = roots[1];
                str_op = roots[2];
                unit = roots[3];
                acc_label = roots[4];
                let live = self.node_count();
                let next_headroom = live
                    .saturating_sub(perm_watermark)
                    .max(min_gc_headroom)
                    .min(max_headroom);
                gc_threshold = live.saturating_add(next_headroom);
            }

            let Node::Fork(tag, payload) = self.node(cur) else {
                return Err(IoError::Other("io-executor: program node is not Pure/Op".into()));
            };
            if tag == str_pure {
                return Ok(DispIoExecResult { performed, exit_tree: payload, exit_code: 0 });
            }
            if tag != str_op {
                return Err(IoError::Other("io-executor: unknown Eff tag".into()));
            }
            if performed >= max_ops {
                return Err(IoError::Other(format!("io-executor: exceeded max_ops ({max_ops})")));
            }

            let Node::Fork(op_node, rest) = self.node(payload) else {
                return Err(IoError::Other("io-executor: malformed Op node".into()));
            };
            let Node::Fork(arg, mut k) = self.node(rest) else {
                return Err(IoError::Other("io-executor: malformed Op arg/continuation".into()));
            };

            // Decode `(eff, op)` directly or via record accessor `op_node.label`
            let (eff, op) = match self.node(op_node) {
                Node::Fork(el, ol) => match (self.decode_disp_string(el), self.decode_disp_string(ol)) {
                    (Some(e), Some(o)) if !e.is_empty() && !o.is_empty() => (e, o),
                    _ => {
                        let lbl = self
                            .reduce(op_node, acc_label, &mut budget)
                            .map_err(|_| IoError::Other("io-executor: budget/loop reading op.label".into()))?;
                        let Node::Fork(l, r) = self.node(lbl) else {
                            return Err(IoError::Other("io-executor: unreadable op.label".into()));
                        };
                        (
                            self.decode_disp_string(l).ok_or_else(|| IoError::Other("bad eff label".into()))?,
                            self.decode_disp_string(r).ok_or_else(|| IoError::Other("bad op label".into()))?,
                        )
                    }
                },
                _ => return Err(IoError::Other("io-executor: unreadable op node".into())),
            };

            let resp_res: Result<u32, IoError> = match (eff.as_str(), op.as_str()) {
                // Stdio
                ("IO", "print") => {
                    let s = self.decode_disp_string(arg).unwrap_or_default();
                    host.print(&s).map(|()| unit)
                }
                ("IO", "eprint") => {
                    let s = self.decode_disp_string(arg).unwrap_or_default();
                    host.eprint(&s).map(|()| unit)
                }
                ("IO", "write_stdout") => {
                    let s = self.decode_disp_string(arg).unwrap_or_default();
                    host.write_stdout(s.as_bytes()).map(|n| self.encode_disp_nat(n as u64))
                }
                ("IO", "read_line") => host.read_line().map(|s| self.encode_disp_string(&s)),
                ("IO", "read_all") => host.read_stdin_all().map(|s| self.encode_disp_string(&s)),

                // Filesystem
                ("FS", "read_file") => {
                    let p = self.decode_disp_string(arg).unwrap_or_default();
                    match host.read_file(&p) {
                        Ok(s) => {
                            let st = self.encode_disp_string(&s);
                            Ok(self.encode_disp_ok(st))
                        }
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("FS", "write_file") => {
                    let Node::Fork(p_h, c_h) = self.node(arg) else {
                        return Err(IoError::Other("FS/write_file expects pair(path, content)".into()));
                    };
                    let p = self.decode_disp_string(p_h).unwrap_or_default();
                    let bytes = self.decode_disp_bytes(c_h).unwrap_or_default();
                    match host.write_bytes(&p, &bytes) {
                        Ok(()) => Ok(self.encode_disp_ok(unit)),
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("FS", "chmod_exec") => {
                    let p = self.decode_disp_string(arg).unwrap_or_default();
                    match host.chmod_exec(&p) {
                        Ok(()) => Ok(self.encode_disp_ok(unit)),
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("FS", "rename") => {
                    let Node::Fork(s_h, d_h) = self.node(arg) else {
                        return Err(IoError::Other("FS/rename expects pair(src, dst)".into()));
                    };
                    let src = self.decode_disp_string(s_h).unwrap_or_default();
                    let dst = self.decode_disp_string(d_h).unwrap_or_default();
                    match host.rename(&src, &dst) {
                        Ok(()) => Ok(self.encode_disp_ok(unit)),
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("FS", "exists") => {
                    let p = self.decode_disp_string(arg).unwrap_or_default();
                    host.exists(&p).map(|b| self.encode_disp_bool(b))
                }
                ("FS", "list_dir") => {
                    let p = self.decode_disp_string(arg).unwrap_or_default();
                    match host.list_dir(&p) {
                        Ok(xs) => {
                            let handles: Vec<u32> = xs.iter().map(|s| self.encode_disp_string(s)).collect();
                            let list = self.encode_disp_list(&handles);
                            Ok(self.encode_disp_ok(list))
                        }
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("FS", "mkdir") => {
                    let p = self.decode_disp_string(arg).unwrap_or_default();
                    match host.mkdir(&p) {
                        Ok(()) => Ok(self.encode_disp_ok(unit)),
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("FS", "remove") => {
                    let p = self.decode_disp_string(arg).unwrap_or_default();
                    match host.remove(&p) {
                        Ok(()) => Ok(self.encode_disp_ok(unit)),
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }

                // Clock
                ("Clock", "now_ms") => host.now_ms().map(|ms| self.encode_disp_string(&ms.to_string())),
                ("Clock", "monotonic_ns") => host.monotonic_ns().map(|ns| self.encode_disp_string(&ns.to_string())),
                ("Clock", "rdtsc") => host.monotonic_ns().map(|ns| self.encode_disp_string(&ns.to_string())),
                ("Clock", "sleep_ms") => {
                    let ms = self.decode_disp_nat(arg);
                    host.sleep_ms(ms).map(|()| unit)
                }

                // Environment & Process
                ("Env", "get") => {
                    let key = self.decode_disp_string(arg).unwrap_or_default();
                    host.get_env(&key).map(|opt| match opt {
                        Some(v) => {
                            let st = self.encode_disp_string("Some");
                            let sv = self.encode_disp_string(&v);
                            self.fork(st, sv)
                        }
                        None => {
                            let nt = self.encode_disp_string("None");
                            self.fork(nt, LEAF_ID)
                        }
                    })
                }
                ("Env", "args") => host.args().map(|xs| {
                    let hs: Vec<u32> = xs.iter().map(|s| self.encode_disp_string(s)).collect();
                    self.encode_disp_list(&hs)
                }),
                ("Env", "cwd") => host.cwd().map(|s| self.encode_disp_string(&s)),
                ("Env", "platform") => Ok(self.encode_disp_string(host.platform_name())),
                ("Proc", "exit") => {
                    let code = self.decode_disp_nat(arg) as i32;
                    host.exit(code).map(|()| unit)
                }
                ("Proc", "exec") => {
                    let Node::Fork(cmd_h, rest_h) = self.node(arg) else {
                        return Err(IoError::Other("Proc/exec expects pair(cmd, pair(argv, stdin))".into()));
                    };
                    let Node::Fork(argv_h, stdin_h) = self.node(rest_h) else {
                        return Err(IoError::Other("Proc/exec expects pair(argv, stdin)".into()));
                    };
                    let cmd = self.decode_disp_string(cmd_h).unwrap_or_default();
                    let mut argv = Vec::new();
                    let mut cur_a = argv_h;
                    for _ in 0..4096 {
                        match self.node(cur_a) {
                            Node::Leaf => break,
                            Node::Fork(hd, tl) => {
                                argv.push(self.decode_disp_string(hd).unwrap_or_default());
                                cur_a = tl;
                            }
                            _ => break,
                        }
                    }
                    let stdin_s = self.decode_disp_string(stdin_h).unwrap_or_default();
                    match host.exec(&cmd, &argv, &stdin_s) {
                        Ok((code, out_s, err_s)) => {
                            let c_h = self.encode_disp_nat(code.max(0) as u64);
                            let o_h = self.encode_disp_string(&out_s);
                            let e_h = self.encode_disp_string(&err_s);
                            let oe = self.fork(o_h, e_h);
                            let res = self.fork(c_h, oe);
                            Ok(self.encode_disp_ok(res))
                        }
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }

                // Randomness
                ("Rand", "u64") => host.random_u64().map(|v| self.encode_disp_string(&v.to_string())),

                // Self-hosting runtime ops: emit portable DAG image, pack standalone binary, bench/install x86
                ("Runtime", "dump_dag") => {
                    let dag = crate::dump_disp_dag_image(self, arg);
                    Ok(self.encode_disp_string(&dag))
                }
                ("Runtime", "pack_bin") => {
                    let Node::Fork(out_h, rest_h) = self.node(arg) else {
                        return Err(IoError::Other("Runtime/pack_bin expects pair(out_path, pair(prog_tree, cap_directives))".into()));
                    };
                    let Node::Fork(prog_h, dirs_h) = self.node(rest_h) else {
                        return Err(IoError::Other("Runtime/pack_bin expects pair(prog_tree, cap_directives)".into()));
                    };
                    let out_path = self.decode_disp_string(out_h).unwrap_or_default();
                    let mut directives = Vec::new();
                    let mut cur_d = dirs_h;
                    for _ in 0..4096 {
                        match self.node(cur_d) {
                            Node::Leaf => break,
                            Node::Fork(hd, tl) => {
                                if let Some(s) = self.decode_disp_string(hd) {
                                    directives.push(s);
                                }
                                cur_d = tl;
                            }
                            _ => break,
                        }
                    }
                    let dag_bytes = crate::dump_disp_dag_bytes(self, prog_h);
                    let exe_path = std::env::current_exe().map_err(|e| IoError::Other(format!("current_exe: {e}")))?;
                    let stub_bytes = fs::read(&exe_path).map_err(|e| IoError::Other(format!("read stub: {e}")))?;
                    let packed = crate::pack_embedded_binary(&stub_bytes, &directives, &dag_bytes);
                    match host.write_executable(&out_path, &packed) {
                        Ok(()) => Ok(self.encode_disp_ok(unit)),
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                }
                ("Runtime", "bench_x86") => {
                    if let Node::Fork(code_h, args_h) = self.node(arg) {
                        if let Some(code) = self.decode_x86_byte_list(code_h) {
                            let mut wargs = Vec::new();
                            let mut cur_w = args_h;
                            while let Node::Fork(hd, tl) = self.node(cur_w) {
                                let Some(w) = self.decode_u64_word(hd, 6) else { break };
                                wargs.push(w);
                                cur_w = tl;
                            }
                            let opts = crate::x86::X86BenchOpts {
                                warmup: 8,
                                samples: 11,
                                inner_reps: 1,
                                align_offsets: vec![0],
                                pin_core: None,
                                sandbox_timeout_ms: Some(2000),
                            };
                            match crate::x86::bench_x86_cycles(&code, &wargs, &[], &opts) {
                                Ok(r) => {
                                    let rh = self.encode_u64_word(r.value, 6);
                                    let ch = self.encode_u64_word(r.net_cycles.max(0.0) as u64, 6);
                                    let p = self.fork(rh, ch);
                                    Ok(self.encode_disp_ok(p))
                                }
                                Err(e) => Ok(self.encode_disp_err(&e)),
                            }
                        } else {
                            Ok(self.encode_disp_err("bad code_bytes"))
                        }
                    } else {
                        Ok(self.encode_disp_err("bench_x86 expects pair(code_bytes, word_args)"))
                    }
                }
                ("Runtime", "bench_x86_tree") => {
                    if let Node::Fork(code_h, rest_h) = self.node(arg) {
                        if let Node::Fork(tc_h, args_h) = self.node(rest_h) {
                            match (
                                self.decode_x86_byte_list(code_h),
                                self.decode_x86_handle_list(tc_h),
                                self.decode_x86_handle_list(args_h),
                            ) {
                                (Some(code), Some(tconsts), Some(args)) => {
                                    match crate::x86::bench_x86_tree_cycles(
                                        self, &code, &tconsts, &args, 256, true, 4, 9,
                                    ) {
                                        Ok(r) if r.status == 0 => {
                                            let ch = self.encode_u64_word(r.median_cycles.max(0.0) as u64, 6);
                                            let p = self.fork(r.value_handle, ch);
                                            Ok(self.encode_disp_ok(p))
                                        }
                                        Ok(_) => Ok(self.encode_disp_err("trap")),
                                        Err(e) => Ok(self.encode_disp_err(&e)),
                                    }
                                }
                                _ => Ok(self.encode_disp_err("bad bench_x86_tree inputs")),
                            }
                        } else {
                            Ok(self.encode_disp_err("bench_x86_tree expects pair(tconsts, args)"))
                        }
                    } else {
                        Ok(self.encode_disp_err("bench_x86_tree expects pair(code_bytes, pair(tconsts, args))"))
                    }
                }
                ("Runtime", "host_arch") => Ok(self.encode_disp_string(std::env::consts::ARCH)),
                ("Runtime", "install_x86") => {
                    let parsed = match self.node(arg) {
                        Node::Fork(fn_h, r1) => match self.node(r1) {
                            Node::Fork(code_h, r2) => match self.node(r2) {
                                Node::Fork(tc_h, r3) => match self.node(r3) {
                                    Node::Fork(ar_h, _cert_h) => Some((fn_h, code_h, tc_h, ar_h)),
                                    _ => None,
                                },
                                _ => None,
                            },
                            _ => None,
                        },
                        _ => None,
                    };
                    if let Some((fn_h, code_h, tc_h, ar_h)) = parsed {
                        let arity = u32::try_from(self.decode_disp_nat(ar_h)).unwrap_or(0);
                        if self.register_x86_morphism_disp(fn_h, code_h, tc_h, arity, true) {
                            Ok(self.encode_disp_ok(unit))
                        } else {
                            Ok(self.encode_disp_err("install_x86 failed"))
                        }
                    } else {
                        Ok(self.encode_disp_err("install_x86 bad arg"))
                    }
                }
                ("Runtime", "bench_aarch64_tree") => {
                    if self.morphisms.disabled {
                        Ok(self.encode_disp_err("bench_aarch64_tree disabled under strict-kernel"))
                    } else if let Node::Fork(code_h, rest_h) = self.node(arg) {
                        if let Node::Fork(tc_h, args_h) = self.node(rest_h) {
                            match (
                                self.decode_x86_byte_list(code_h),
                                self.decode_x86_handle_list(tc_h),
                                self.decode_x86_handle_list(args_h),
                            ) {
                                (Some(code), Some(tconsts), Some(args)) => {
                                    match crate::aarch64::bench_aarch64_tree_cycles(
                                        self, &code, &tconsts, &args, 256, true, 4, 9, Some(2000),
                                    ) {
                                        Ok(r) if r.status == 0 => {
                                            let ch = self.encode_u64_word(r.median_ticks.max(0.0) as u64, 6);
                                            let p = self.fork(r.value_handle, ch);
                                            Ok(self.encode_disp_ok(p))
                                        }
                                        Ok(_) => Ok(self.encode_disp_err("trap")),
                                        Err(e) => Ok(self.encode_disp_err(&e)),
                                    }
                                }
                                _ => Ok(self.encode_disp_err("bad bench_aarch64_tree inputs")),
                            }
                        } else {
                            Ok(self.encode_disp_err("bench_aarch64_tree expects pair(tconsts, args)"))
                        }
                    } else {
                        Ok(self.encode_disp_err("bench_aarch64_tree expects pair(code_bytes, pair(tconsts, args))"))
                    }
                }
                ("Runtime", "install_aarch64") => {
                    let parsed = match self.node(arg) {
                        Node::Fork(fn_h, r1) => match self.node(r1) {
                            Node::Fork(code_h, r2) => match self.node(r2) {
                                Node::Fork(tc_h, r3) => match self.node(r3) {
                                    Node::Fork(ar_h, _cert_h) => Some((fn_h, code_h, tc_h, ar_h)),
                                    _ => None,
                                },
                                _ => None,
                            },
                            _ => None,
                        },
                        _ => None,
                    };
                    if let Some((fn_h, code_h, tc_h, ar_h)) = parsed {
                        let arity = u32::try_from(self.decode_disp_nat(ar_h)).unwrap_or(0);
                        if self.register_aarch64_morphism_disp(fn_h, code_h, tc_h, arity, true) {
                            Ok(self.encode_disp_ok(unit))
                        } else {
                            Ok(self.encode_disp_err("install_aarch64 failed"))
                        }
                    } else {
                        Ok(self.encode_disp_err("install_aarch64 bad arg"))
                    }
                }
                ("FS", "file_region") => (|| -> Result<u32, IoError> {
                    let Node::Fork(path_h, range_h) = self.node(arg) else {
                        return Ok(self.encode_disp_err("file_region expects pair(path, pair(start, count))"));
                    };
                    let Node::Fork(start_h, count_h) = self.node(range_h) else {
                        return Ok(self.encode_disp_err("file_region expects pair(start, count)"));
                    };
                    let Some(path) = self.decode_disp_string(path_h).filter(|s| !s.is_empty()) else {
                        return Ok(self.encode_disp_err("file_region bad path"));
                    };
                    let Some(start) = self.decode_u64_word(start_h, 6) else {
                        return Ok(self.encode_disp_err("file_region bad start"));
                    };
                    let Some(count) = self.decode_u64_word(count_h, 6) else {
                        return Ok(self.encode_disp_err("file_region bad count"));
                    };
                    match host.read_bytes_bounded(&path, MAX_REGION_FILE_BYTES) {
                        Ok(mut bytes) => {
                            let len = bytes.len() as u64;
                            if start > len || count > len - start {
                                return Ok(self.encode_disp_err("file_region out of bounds"));
                            }
                            let s = start as usize;
                            let c = count as usize;
                            let region_h = self.encode_disp_bytes(&bytes[s..s + c]);
                            bytes[s..s + c].fill(0);
                            let digest = crate::sha256::sha256_bytes(&bytes);
                            let digest_h = self.encode_disp_bytes(&digest);
                            let pair = self.fork(region_h, digest_h);
                            Ok(self.encode_disp_ok(pair))
                        }
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                })(),
                ("FS", "read_file_sha") => (|| -> Result<u32, IoError> {
                    let Node::Fork(path_h, zero_pfx_h) = self.node(arg) else {
                        return Ok(self.encode_disp_err("read_file_sha expects pair(path, zero_prefix)"));
                    };
                    let Some(path) = self.decode_disp_string(path_h).filter(|s| !s.is_empty()) else {
                        return Ok(self.encode_disp_err("read_file_sha bad path"));
                    };
                    let Some(zero_pfx) = self.decode_u64_word(zero_pfx_h, 6) else {
                        return Ok(self.encode_disp_err("read_file_sha bad zero_prefix"));
                    };
                    match host.read_bytes_bounded(&path, MAX_READ_SHA_BYTES) {
                        Ok(mut bytes) => {
                            if zero_pfx > bytes.len() as u64 {
                                return Ok(self.encode_disp_err("read_file_sha prefix out of bounds"));
                            }
                            let content_h = self.encode_disp_bytes(&bytes);
                            bytes[..zero_pfx as usize].fill(0);
                            let digest = crate::sha256::sha256_bytes(&bytes);
                            let digest_h = self.encode_disp_bytes(&digest);
                            let pair = self.fork(content_h, digest_h);
                            Ok(self.encode_disp_ok(pair))
                        }
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                    }
                })(),
                ("Runtime", "load_elf_dag_sha") => (|| -> Result<u32, IoError> {
                    let Node::Fork(path_h, meta_h) = self.node(arg) else {
                        return Ok(self.encode_disp_err(
                            "load_elf_dag_sha expects pair(dag_path, pair(root_id, want_k))",
                        ));
                    };
                    let Node::Fork(root_h, want_k_h) = self.node(meta_h) else {
                        return Ok(self.encode_disp_err("load_elf_dag_sha expects pair(root_id, want_k)"));
                    };
                    let Some(dag_path) = self.decode_disp_string(path_h).filter(|s| !s.is_empty()) else {
                        return Ok(self.encode_disp_err("load_elf_dag_sha failed"));
                    };
                    let Some(root_id) = self.decode_u64_word(root_h, 6) else {
                        return Ok(self.encode_disp_err("load_elf_dag_sha failed"));
                    };
                    let Some(want_k) = self.decode_u64_word(want_k_h, 6) else {
                        return Ok(self.encode_disp_err("load_elf_dag_sha failed"));
                    };
                    if root_id == 0 || want_k > PACK_MAX_WORDS || root_id >= 3 + want_k {
                        return Ok(self.encode_disp_err("load_elf_dag_sha failed"));
                    }
                    match host.read_bytes_bounded(&dag_path, (PACK_MAX_WORDS as usize) * 8) {
                        Ok(bytes) => {
                            let Ok(tree_h) = self.load_validated_elf_dag(&bytes, root_id, Some(want_k)) else {
                                return Ok(self.encode_disp_err("load_elf_dag_sha failed"));
                            };
                            let digest = crate::sha256::sha256_bytes(&bytes);
                            let digest_h = self.encode_disp_bytes(&digest);
                            let pair = self.fork(tree_h, digest_h);
                            Ok(self.encode_disp_ok(pair))
                        }
                        Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                        Err(_) => Ok(self.encode_disp_err("load_elf_dag_sha failed")),
                    }
                })(),
                ("Runtime", "load_elf_dag") => (|| -> Result<u32, IoError> {
                    if let Node::Fork(path_h, root_h) = self.node(arg) {
                        let Some(dag_path) = self.decode_disp_string(path_h).filter(|s| !s.is_empty()) else {
                            return Ok(self.encode_disp_err("load_elf_dag failed"));
                        };
                        let Some(root_id) = self.decode_u64_word(root_h, 6) else {
                            return Ok(self.encode_disp_err("load_elf_dag bad root_id"));
                        };
                        if root_id == 0 {
                            return Ok(self.encode_disp_err("load_elf_dag failed"));
                        }
                        match host.read_bytes_bounded(&dag_path, (PACK_MAX_WORDS as usize) * 8) {
                            Ok(bytes) => match self.load_validated_elf_dag(&bytes, root_id, None) {
                                Ok(tree_h) => Ok(self.encode_disp_ok(tree_h)),
                                Err(_) => Ok(self.encode_disp_err("load_elf_dag failed")),
                            },
                            Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                            Err(_) => Ok(self.encode_disp_err("load_elf_dag failed")),
                        }
                    } else {
                        Ok(self.encode_disp_err("load_elf_dag expects pair(dag_path, root_id)"))
                    }
                })(),
                ("Runtime", "pack_elf_dag") => {
                    if let Node::Fork(path_h, roots_h) = self.node(arg) {
                        let dag_path = self.decode_disp_string(path_h).unwrap_or_default();
                        let mut roots = Vec::new();
                        let mut cur_r = roots_h;
                        while let Node::Fork(hd, tl) = self.node(cur_r) {
                            roots.push(hd);
                            cur_r = tl;
                        }
                        let (dag_bytes, root_ids, k) = crate::pack_trees_dag_fast(self, &roots);
                        match host.write_bytes(&dag_path, &dag_bytes) {
                            Ok(()) => {
                                let mut ids_list = LEAF_ID;
                                for &rid in root_ids.iter().rev() {
                                    let w = self.encode_u64_word(rid, 6);
                                    ids_list = self.fork(w, ids_list);
                                }
                                let k_h = self.encode_u64_word(k, 6);
                                let pair_h = self.fork(k_h, ids_list);
                                Ok(self.encode_disp_ok(pair_h))
                            }
                            Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                            Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                        }
                    } else {
                        Ok(self.encode_disp_err("pack_elf_dag expects pair(dag_path, roots)"))
                    }
                }
                ("Runtime", "write_elf64") => {
                    let parsed = match self.node(arg) {
                        Node::Fork(out_h, r1) => match self.node(r1) {
                            Node::Fork(pref_h, r2) => match self.node(r2) {
                                Node::Fork(jits_h, r3) => match self.node(r3) {
                                    Node::Fork(mid_h, dag_h) => Some((out_h, pref_h, jits_h, mid_h, dag_h)),
                                    _ => None,
                                },
                                _ => None,
                            },
                            _ => None,
                        },
                        _ => None,
                    };
                    if let Some((out_h, pref_h, jits_h, mid_h, dag_h)) = parsed {
                        let out_path = self.decode_disp_string(out_h).unwrap_or_default();
                        let dag_path = self.decode_disp_string(dag_h).unwrap_or_default();
                        let prefix = self.decode_disp_bytes(pref_h).unwrap_or_default();
                        let mid_suffix = self.decode_disp_bytes(mid_h).unwrap_or_default();
                        let mut blobs: Vec<u8> = Vec::new();
                        let mut cur_j = jits_h;
                        while let Node::Fork(hd, tl) = self.node(cur_j) {
                            if let Some(bs) = self.decode_disp_bytes(hd) {
                                blobs.extend_from_slice(&bs);
                            }
                            cur_j = tl;
                        }
                        match host.read_bytes_bounded(&dag_path, (8 << 20) * 8) {
                            Ok(dag_bytes) => {
                                let mut full = Vec::with_capacity(
                                    prefix.len() + blobs.len() + mid_suffix.len() + dag_bytes.len(),
                                );
                                full.extend_from_slice(&prefix);
                                full.extend_from_slice(&blobs);
                                full.extend_from_slice(&mid_suffix);
                                full.extend_from_slice(&dag_bytes);
                                let total_len = full.len();
                                match host.write_executable(&out_path, &full) {
                                    Ok(()) => {
                                        let len_s = self.encode_disp_string(&total_len.to_string());
                                        Ok(self.encode_disp_ok(len_s))
                                    }
                                    Err(e @ IoError::CapabilityDenied { .. })
                                    | Err(e @ IoError::Divergence(_)) => Err(e),
                                    Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                                }
                            }
                            Err(e @ IoError::CapabilityDenied { .. }) | Err(e @ IoError::Divergence(_)) => Err(e),
                            Err(e) => Ok(self.encode_disp_err(&e.to_string())),
                        }
                    } else {
                        Ok(self.encode_disp_err("write_elf64 bad arg"))
                    }
                }
                ("Runtime", "gc_tick") => {
                    if min_gc_headroom == 0 || self.node_count() >= gc_threshold {
                        let mut roots = [k, str_pure, str_op, unit, acc_label];
                        self.gc_compact(perm_watermark, &mut roots);
                        k = roots[0];
                        str_pure = roots[1];
                        str_op = roots[2];
                        unit = roots[3];
                        acc_label = roots[4];
                        let live = self.node_count();
                        let next_headroom = if min_gc_headroom == 0 {
                            0
                        } else {
                            live.saturating_sub(perm_watermark)
                                .max(min_gc_headroom)
                                .min(max_headroom)
                        };
                        gc_threshold = live.saturating_add(next_headroom);
                    }
                    Ok(unit)
                }
                ("Runtime", "read_profile") => Ok(LEAF_ID),

                _ => Err(IoError::Other(format!("io-executor: no handler for {eff}/{op}"))),
            };

            let resp = match resp_res {
                Ok(r) => r,
                Err(IoError::Exit(code)) => {
                    let exit_tree = self.encode_disp_nat(code.max(0) as u64);
                    return Ok(DispIoExecResult {
                        performed: performed + 1,
                        exit_tree,
                        exit_code: code,
                    });
                }
                Err(e) => return Err(e),
            };

            performed += 1;
            cur = self
                .reduce(k, resp, &mut budget)
                .map_err(|_| IoError::Other("io-executor: budget exhausted or loop in continuation".into()))?;
        }
    }
}
