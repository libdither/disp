//! Minimal W^X `mmap` + `mprotect` x86-64 machine-code runner for `lib/x86/emit.disp`.
//!
//! Zero external crate dependencies: uses POSIX `mmap` / `mprotect` / `munmap` directly on
//! `x86_64` Unix hosts (and returns a clean `Err` on other architectures/OSes).
//!
//! Calling convention (System V AMD64 ABI, matching `lib/x86/eval.disp`):
//!   `extern "C" fn(rdi: u64, rsi: u64, rdx: u64, rcx: u64, r8_mem_ptr: *mut u64, r9_mem_len: u64) -> u64`
//!   - `RDI..RCX` = `args[0..4]` (zero-padded)
//!   - `R8`       = pointer to mutable linear memory buffer (`mem.as_mut_ptr()`)
//!   - `R9`       = word count (`mem.len() as u64`)
//!   - `RAX`      = 64-bit return value

use std::time::Instant;

use crate::arena::{Arena, Node};

/// Outcome of executing emitted x86-64 bytes on hardware.
#[derive(Debug, Clone, PartialEq)]
pub struct X86ExecResult {
    pub value: u64,
    pub mem_out: Vec<u64>,
    pub exec_ns: f64,
}

/// True when this host can execute emitted x86-64 machine code natively.
pub const fn x86_supported() -> bool {
    cfg!(all(target_arch = "x86_64", unix))
}

const MAX_CODE_BYTES: usize = 16 * 1024 * 1024;

#[cfg(all(target_arch = "x86_64", unix))]
mod posix {
    use std::ffi::c_void;

    const PROT_READ: i32 = 0x1;
    const PROT_WRITE: i32 = 0x2;
    const PROT_EXEC: i32 = 0x4;
    const MAP_PRIVATE: i32 = 0x02;
    #[cfg(target_os = "macos")]
    const MAP_ANON: i32 = 0x1000;
    #[cfg(not(target_os = "macos"))]
    const MAP_ANON: i32 = 0x20;
    const PAGE_SIZE: usize = 4096;

    extern "C" {
        fn mmap(
            addr: *mut c_void,
            length: usize,
            prot: i32,
            flags: i32,
            fd: i32,
            offset: isize,
        ) -> *mut c_void;
        fn mprotect(addr: *mut c_void, len: usize, prot: i32) -> i32;
        fn munmap(addr: *mut c_void, length: usize) -> i32;
    }

    pub struct MappedExec {
        ptr: *mut c_void,
        len: usize,
    }

    impl MappedExec {
        /// Map `code` RW, copy bytes, then flip strictly to RX (W^X).
        pub fn new(code: &[u8]) -> Result<Self, String> {
            let map_len = (code.len() + PAGE_SIZE - 1) & !(PAGE_SIZE - 1);
            let ptr = unsafe {
                mmap(
                    std::ptr::null_mut(),
                    map_len,
                    PROT_READ | PROT_WRITE,
                    MAP_PRIVATE | MAP_ANON,
                    -1,
                    0,
                )
            };
            // POSIX MAP_FAILED is `(void*)-1`.
            if ptr.is_null() || (ptr as isize) == -1 {
                return Err("x86_64 runner: mmap failed".into());
            }
            let guard = MappedExec { ptr, len: map_len };
            unsafe {
                std::ptr::copy_nonoverlapping(code.as_ptr(), ptr as *mut u8, code.len());
                if mprotect(ptr, map_len, PROT_READ | PROT_EXEC) != 0 {
                    return Err("x86_64 runner: mprotect(PROT_READ|PROT_EXEC) failed".into());
                }
            }
            Ok(guard)
        }

        pub fn as_fn(&self) -> extern "C" fn(u64, u64, u64, u64, *mut u64, u64) -> u64 {
            unsafe { std::mem::transmute(self.ptr) }
        }
    }

    impl Drop for MappedExec {
        fn drop(&mut self) {
            unsafe {
                let _ = munmap(self.ptr, self.len);
            }
        }
    }
}

/// Execute raw x86-64 machine code under the System V AMD64 ABI (`RDI..RCX`, `R8=mem`, `R9=len`).
/// `reps` controls how many times the mapped function is invoked for mean timing (`>= 1`).
pub fn exec_x86_64(
    code: &[u8],
    args: &[u64],
    mem: &[u64],
    reps: u32,
) -> Result<X86ExecResult, String> {
    if code.is_empty() {
        return Err("x86_64 runner: empty machine-code buffer".into());
    }
    if code.len() > MAX_CODE_BYTES {
        return Err(format!(
            "x86_64 runner: code size {} exceeds {} byte limit",
            code.len(),
            MAX_CODE_BYTES
        ));
    }

    #[cfg(all(target_arch = "x86_64", unix))]
    {
        let mapped = posix::MappedExec::new(code)?;
        let f = mapped.as_fn();
        let a0 = args.first().copied().unwrap_or(0);
        let a1 = args.get(1).copied().unwrap_or(0);
        let a2 = args.get(2).copied().unwrap_or(0);
        let a3 = args.get(3).copied().unwrap_or(0);
        let runs = reps.max(1);
        let mut last_val = 0u64;
        let mut last_mem = Vec::new();

        let t0 = Instant::now();
        for _ in 0..runs {
            let mut buf = mem.to_vec();
            let ptr = if buf.is_empty() {
                std::ptr::null_mut()
            } else {
                buf.as_mut_ptr()
            };
            last_val = f(a0, a1, a2, a3, ptr, buf.len() as u64);
            last_mem = buf;
        }
        let elapsed_ns = t0.elapsed().as_secs_f64() * 1e9 / (runs as f64);

        Ok(X86ExecResult {
            value: last_val,
            mem_out: last_mem,
            exec_ns: elapsed_ns,
        })
    }

    #[cfg(not(all(target_arch = "x86_64", unix)))]
    {
        let _ = (args, mem, reps);
        Err("x86_64 runner: native execution requires an x86_64 Unix host".into())
    }
}

impl Arena {
    /// Decode a Disp `List(Nat)` (with each `Nat` in `0..=255`) emitted by `lib/x86/emit.disp`.
    pub(crate) fn decode_x86_byte_list(&mut self, mut h: u32) -> Option<Vec<u8>> {
        let mut out = Vec::new();
        let mut budget = i64::MAX;
        loop {
            let w = self.whnf(h, &mut budget).ok()?;
            match self.node(w) {
                Node::Leaf => return Some(out),
                Node::Fork(head, tail) => {
                    let b = self.decode_nat_byte(head, &mut budget)?;
                    out.push(b);
                    if out.len() > MAX_CODE_BYTES {
                        return None;
                    }
                    h = tail;
                }
                _ => return None,
            }
        }
    }

    fn decode_nat_byte(&mut self, mut h: u32, budget: &mut i64) -> Option<u8> {
        let mut n: u16 = 0;
        loop {
            let w = self.whnf(h, budget).ok()?;
            match self.node(w) {
                Node::Leaf => return Some(n as u8),
                Node::Fork(l, inner) if l == crate::arena::LEAF_ID => {
                    n += 1;
                    if n > 255 {
                        return None;
                    }
                    h = inner;
                }
                _ => return None,
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rejects_empty_code() {
        assert!(exec_x86_64(&[], &[], &[], 1).is_err());
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_add_bytes_from_emit() {
        // `mov rax, rdi; add rax, rsi; ret` (exact bytes emitted by lib/x86/emit.disp)
        let code = [72u8, 137, 248, 72, 1, 240, 195];
        let res = exec_x86_64(&code, &[19, 23], &[], 1).unwrap();
        assert_eq!(res.value, 42);
        assert!(res.mem_out.is_empty());
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_subroutine_call_and_ret() {
        // 0: mov rax, rdi (48 89 f8)
        // 3: call +1      (e8 01 00 00 00) -> jumps to offset 9
        // 8: ret          (c3)
        // 9: add rax, rax (48 01 c0)
        // 12: ret         (c3)
        let code = [
            0x48, 0x89, 0xf8,
            0xe8, 0x01, 0x00, 0x00, 0x00,
            0xc3,
            0x48, 0x01, 0xc0,
            0xc3,
        ];
        let res = exec_x86_64(&code, &[21], &[], 1).unwrap();
        assert_eq!(res.value, 42);
    }

    #[test]
    #[cfg(all(target_arch = "x86_64", unix))]
    fn runs_memory_load_and_store_via_r8() {
        // load rax, [r8 + 8]; add rax, rdi; store [r8 + 0], rax; ret
        let code = [
            73u8, 139, 128, 8, 0, 0, 0, // mov rax, [r8 + 8]
            72, 1, 248,                  // add rax, rdi
            73, 137, 128, 0, 0, 0, 0,   // mov [r8 + 0], rax
            195,                         // ret
        ];
        let res = exec_x86_64(&code, &[5], &[100, 37], 1).unwrap();
        assert_eq!(res.value, 42);
        assert_eq!(res.mem_out, vec![42, 37]);
    }
}
