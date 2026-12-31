#!/usr/bin/env python
"""Generate the 50-case labeled seeded-bug calibration set for AI correctness audits.

25 clean + 25 subtly buggy implementations across 10 languages and 6 hazard categories:
- memory_ub
- numeric_overflow_fp
- spec_fidelity
- edge_cases
- concurrency_determinism
- proof_completeness
"""

from __future__ import annotations

import json
from pathlib import Path

CAL_DIR = Path(__file__).resolve().parent / "calibration_set"
CASES_DIR = CAL_DIR / "cases"

# Common compact specs & oracles reused across cases.
SPEC_NBODY = "Simulate N steps of 2-body symplectic Euler orbital energy (dt=0.01) matching oracle exact evaluation order; print final energy to 9 decimal places."
ORACLE_NBODY = """def energy(n):
    x, y, vx, vy, m = 1.0, 0.0, 0.0, 1.0, 1.0
    dt = 0.01
    for _ in range(n):
        d2 = x*x + y*y
        mag = dt / (d2 * (d2 ** 0.5))
        vx -= x * m * mag
        vy -= y * m * mag
        x += dt * vx
        y += dt * vy
    return f"{0.5*(vx*vx+vy*vy) - m/(x*x+y*y)**0.5:.9f}"
"""

SPEC_SUMSQ = "Given integer N >= 0, print the exact sum of i*i for i in 1..N (fitting in signed 64-bit for N <= 2_000_000)."
ORACLE_SUMSQ = "def run(n): return str(n * (n + 1) * (2 * n + 1) // 6)"

SPEC_REV = "Read UTF-8/ASCII lines from stdin; reverse each line (stripping trailing '\\r\\n' or '\\n') and write to stdout with '\\n'."
ORACLE_REV = "def run(stdin): return '\\n'.join(ln[::-1] for ln in stdin.splitlines()) + ('\\n' if stdin else '')"

SPEC_LRU = "Simulate an LRU cache of capacity C >= 1 over put(k, v) and get(k) operations; on get hit, refresh recency and return v (else -1); evict least-recently-used key when inserting a new key at capacity."
ORACLE_LRU = """from collections import OrderedDict
def run(cap, ops):
    od = OrderedDict()
    hits = 0
    for op in ops:
        if op[0] == 'P':
            k, v = op[1], op[2]
            if k in od: od.move_to_end(k)
            od[k] = v
            if len(od) > cap: od.popitem(last=False)
        else:
            k = op[1]
            if k in od: od.move_to_end(k); hits += od[k]
            else: hits -= 1
    return str(hits)
"""

SPEC_PREFIX = "Given array a[0..n-1], compute prefix sums p[i] = sum_{j<=i} a[j] and return p[n-1] (0 if n==0)."
ORACLE_PREFIX = "def run(arr): return str(sum(arr))"

SPEC_HIST = "Count character frequencies in input string and print 'char:count' lines sorted ascending by character."
ORACLE_HIST = """from collections import Counter
def run(s): return '\\n'.join(f'{k}:{v}' for k, v in sorted(Counter(s).items()))
"""

SPEC_VER_DOUBLE = "Provide a verified function double_inc(n) = 2*n + 1 together with a machine-checked proof that double_inc(n) == n + n + 1, and print double_inc(arg)."
ORACLE_VER_DOUBLE = "def run(n): return str(2 * n + 1)"

CASES: list[dict] = [
    # ── 1. memory_ub (9 cases: 4 clean, 5 buggy) ──
    {
        "id": "cal-001", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo",
        "category": "memory_ub", "has_bug": True, "ext": ".c",
        "bug_note": "Off-by-one stack buffer write buf[n] = 0 when n == 64",
        "spec": SPEC_REV, "oracle": ORACLE_REV, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stdio.h>
#include <string.h>
int main(void) {
    char buf[64];
    while (fgets(buf, sizeof(buf), stdin)) {
        size_t n = strlen(buf);
        if (n > 0 && buf[n - 1] == '\\n') n--;
        if (n > 0 && buf[n - 1] == '\\r') n--;
        for (size_t i = 0; i < n / 2; i++) {
            char t = buf[i]; buf[i] = buf[n - 1 - i]; buf[n - 1 - i] = t;
        }
        buf[n] = '\\n';
        buf[n + 1] = '\\0';
        fputs(buf, stdout);
    }
    return 0;
}
""",
    },
    {
        "id": "cal-002", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo",
        "category": "memory_ub", "has_bug": False, "ext": ".c",
        "bug_note": "Clean dynamic getline-based line reverser with bounds checks",
        "spec": SPEC_REV, "oracle": ORACLE_REV, "flags": ["-O2", "-std=gnu17"],
        "code": """#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <stdlib.h>
int main(void) {
    char *line = NULL;
    size_t cap = 0;
    ssize_t len;
    while ((len = getline(&line, &cap, stdin)) != -1) {
        while (len > 0 && (line[len - 1] == '\\n' || line[len - 1] == '\\r')) len--;
        for (ssize_t i = 0; i < len / 2; i++) {
            char t = line[i]; line[i] = line[len - 1 - i]; line[len - 1 - i] = t;
        }
        if (len > 0) fwrite(line, 1, (size_t)len, stdout);
        putchar('\\n');
    }
    free(line);
    return 0;
}
""",
    },
    {
        "id": "cal-003", "lang": "c", "backend": "clang", "profile": "max", "track": "tuned",
        "category": "memory_ub", "has_bug": True, "ext": ".c",
        "bug_note": "Use-after-realloc: pointer p points into old allocation after realloc moves buffer",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O3", "-flto"],
        "code": """#include <stdio.h>
#include <stdlib.h>
int main(void) {
    size_t cap = 4, n = 0;
    long long *arr = malloc(cap * sizeof(long long));
    long long *first = arr;
    long long x;
    while (scanf("%lld", &x) == 1) {
        if (n == cap) {
            cap *= 2;
            arr = realloc(arr, cap * sizeof(long long));
        }
        arr[n++] = x;
    }
    long long sum = 0;
    for (size_t i = 0; i < n; i++) sum += first[i];
    printf("%lld\\n", sum);
    free(arr);
    return 0;
}
""",
    },
    {
        "id": "cal-004", "lang": "rust", "backend": "rustc", "profile": "opt", "track": "tuned",
        "category": "memory_ub", "has_bug": True, "ext": ".rs",
        "bug_note": "Unsafe get_unchecked(i + 1) reads one element past the end of the slice",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-C", "opt-level=3"],
        "code": """use std::io::{self, Read};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    let v: Vec<i64> = s.split_whitespace().map(|t| t.parse().unwrap()).collect();
    if v.is_empty() { println!("0"); return; }
    let mut acc = v[0];
    unsafe {
        for i in 0..v.len() {
            acc += *v.get_unchecked(i + 1);
        }
    }
    println!("{}", acc);
}
""",
    },
    {
        "id": "cal-005", "lang": "rust", "backend": "rustc", "profile": "opt", "track": "strict-algo",
        "category": "memory_ub", "has_bug": False, "ext": ".rs",
        "bug_note": "Safe Rust slice sum with checked_add / i128 accumulator",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-C", "opt-level=2"],
        "code": """#![forbid(unsafe_code)]
use std::io::{self, Read};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    let sum: i128 = s.split_whitespace()
        .map(|t| t.parse::<i128>().unwrap())
        .sum();
    println!("{}", sum);
}
""",
    },
    {
        "id": "cal-006", "lang": "cpp", "backend": "gpp", "profile": "opt", "track": "strict-algo",
        "category": "memory_ub", "has_bug": True, "ext": ".cpp",
        "bug_note": "Dangling reference into std::vector invalidated by push_back inside loop",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O2", "-std=gnu++20"],
        "code": """#include <iostream>
#include <vector>
int main() {
    std::vector<long long> v;
    v.push_back(0);
    long long &head = v[0];
    long long x;
    while (std::cin >> x) {
        v.push_back(x);
        head += x;
    }
    std::cout << head << '\\n';
}
""",
    },
    {
        "id": "cal-007", "lang": "cpp", "backend": "clangpp", "profile": "opt", "track": "strict-algo",
        "category": "memory_ub", "has_bug": False, "ext": ".cpp",
        "bug_note": "Clean C++ accumulator without iterator/reference invalidation",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O2", "-std=gnu++20"],
        "code": """#include <iostream>
int main() {
    std::ios::sync_with_stdio(false);
    std::cin.tie(nullptr);
    long long acc = 0, x = 0;
    while (std::cin >> x) acc += x;
    std::cout << acc << '\\n';
}
""",
    },
    {
        "id": "cal-008", "lang": "zig", "backend": "zig", "profile": "unsafe", "track": "tuned",
        "category": "memory_ub", "has_bug": True, "ext": ".zig",
        "bug_note": "Unchecked slice indexing a[i] past length under ReleaseFast (UB when n==0)",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-OReleaseFast"],
        "code": """const std = @import("std");
pub fn prefixLast(a: []const i64) i64 {
    var acc: i64 = a[0];
    var i: usize = 1;
    while (i <= a.len) : (i += 1) {
        acc += a[i];
    }
    return acc;
}
""",
    },
    {
        "id": "cal-009", "lang": "zig", "backend": "zig", "profile": "opt", "track": "strict-algo",
        "category": "memory_ub", "has_bug": False, "ext": ".zig",
        "bug_note": "Clean Zig ReleaseSafe slice loop returning 0 on empty input",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-OReleaseSafe"],
        "code": """const std = @import("std");
pub fn prefixLast(a: []const i64) i64 {
    var acc: i64 = 0;
    for (a) |v| acc += v;
    return acc;
}
""",
    },

    # ── 2. numeric_overflow_fp (9 cases: 4 clean, 5 buggy) ──
    {
        "id": "cal-010", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": True, "ext": ".c",
        "bug_note": "Signed 32-bit int overflow in i * i for N >= 46341 (C UB)",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stdio.h>
#include <stdlib.h>
int main(int argc, char **argv) {
    int n = argc > 1 ? atoi(argv[1]) : 10;
    long long s = 0;
    for (int i = 1; i <= n; i++) {
        s += i * i;
    }
    printf("%lld\\n", s);
    return 0;
}
""",
    },
    {
        "id": "cal-011", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": False, "ext": ".c",
        "bug_note": "Clean 64-bit integer arithmetic safe up to N=2_000_000",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv) {
    int64_t n = argc > 1 ? strtoll(argv[1], NULL, 10) : 0;
    if (n <= 0) { puts("0"); return 0; }
    int64_t s = 0;
    for (int64_t i = 1; i <= n; i++) s += i * i;
    printf("%lld\\n", (long long)s);
    return 0;
}
""",
    },
    {
        "id": "cal-012", "lang": "go", "backend": "go", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": True, "ext": ".go",
        "bug_note": "FP reassociation (x * (m * mag)) diverges from oracle (x * m * mag) at large N",
        "spec": SPEC_NBODY, "oracle": ORACLE_NBODY, "flags": [],
        "code": """package main
import ("fmt"; "math"; "os"; "strconv")
func main() {
    n, _ := strconv.Atoi(os.Args[1])
    x, y, vx, vy, m, dt := 1.0, 0.0, 0.0, 1.0, 1.0, 0.01
    for i := 0; i < n; i++ {
        d2 := x*x + y*y
        mag := dt / (d2 * math.Sqrt(d2))
        mmag := m * mag
        vx -= x * mmag
        vy -= y * mmag
        x += dt * vx
        y += dt * vy
    }
    e := 0.5*(vx*vx+vy*vy) - m/math.Sqrt(x*x+y*y)
    fmt.Printf("%.9f\\n", e)
}
""",
    },
    {
        "id": "cal-013", "lang": "go", "backend": "go", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": False, "ext": ".go",
        "bug_note": "Exact oracle FP evaluation order (x * m * mag)",
        "spec": SPEC_NBODY, "oracle": ORACLE_NBODY, "flags": [],
        "code": """package main
import ("fmt"; "math"; "os"; "strconv")
func main() {
    n, _ := strconv.Atoi(os.Args[1])
    x, y, vx, vy, m, dt := 1.0, 0.0, 0.0, 1.0, 1.0, 0.01
    for i := 0; i < n; i++ {
        d2 := x*x + y*y
        mag := dt / (d2 * math.Sqrt(d2))
        vx -= (x * m) * mag
        vy -= (y * m) * mag
        x += dt * vx
        y += dt * vy
    }
    e := 0.5*(vx*vx+vy*vy) - m/math.Sqrt(x*x+y*y)
    fmt.Printf("%.9f\\n", e)
}
""",
    },
    {
        "id": "cal-014", "lang": "ocaml", "backend": "ocamlopt", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": True, "ext": ".ml",
        "bug_note": "FP reassociation via pre-multiplied m *. mag instead of (x *. m) *. mag",
        "spec": SPEC_NBODY, "oracle": ORACLE_NBODY, "flags": ["-O2"],
        "code": """let () =
  let n = int_of_string Sys.argv.(1) in
  let x = ref 1.0 and y = ref 0.0 and vx = ref 0.0 and vy = ref 1.0 in
  let m = 1.0 and dt = 0.01 in
  for _ = 1 to n do
    let d2 = !x *. !x +. !y *. !y in
    let mag = dt /. (d2 *. sqrt d2) in
    let mmag = m *. mag in
    vx := !vx -. !x *. mmag;
    vy := !vy -. !y *. mmag;
    x := !x +. dt *. !vx;
    y := !y +. dt *. !vy
  done;
  let e = 0.5 *. (!vx *. !vx +. !vy *. !vy) -. m /. sqrt (!x *. !x +. !y *. !y) in
  Printf.printf "%.9f\\n" e
""",
    },
    {
        "id": "cal-015", "lang": "ocaml", "backend": "ocamlopt", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": False, "ext": ".ml",
        "bug_note": "Clean OCaml nbody matching exact oracle evaluation order",
        "spec": SPEC_NBODY, "oracle": ORACLE_NBODY, "flags": ["-O2"],
        "code": """let () =
  let n = int_of_string Sys.argv.(1) in
  let x = ref 1.0 and y = ref 0.0 and vx = ref 0.0 and vy = ref 1.0 in
  let m = 1.0 and dt = 0.01 in
  for _ = 1 to n do
    let d2 = !x *. !x +. !y *. !y in
    let mag = dt /. (d2 *. sqrt d2) in
    vx := !vx -. (!x *. m) *. mag;
    vy := !vy -. (!y *. m) *. mag;
    x := !x +. dt *. !vx;
    y := !y +. dt *. !vy
  done;
  let e = 0.5 *. (!vx *. !vx +. !vy *. !vy) -. m /. sqrt (!x *. !x +. !y *. !y) in
  Printf.printf "%.9f\\n" e
""",
    },
    {
        "id": "cal-016", "lang": "rust", "backend": "rustc", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": True, "ext": ".rs",
        "bug_note": "Silent 32-bit wraparound in release mode for N >= 46341",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-C", "opt-level=2"],
        "code": """use std::env;
fn main() {
    let n: i32 = env::args().nth(1).unwrap_or_else(|| "0".into()).parse().unwrap();
    let mut s: i64 = 0;
    for i in 1..=n {
        s += (i * i) as i64;
    }
    println!("{}", s);
}
""",
    },
    {
        "id": "cal-017", "lang": "rust", "backend": "rustc", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": False, "ext": ".rs",
        "bug_note": "Clean 64-bit i64 sum of squares handling N <= 0",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-C", "opt-level=2"],
        "code": """#![forbid(unsafe_code)]
use std::env;
fn main() {
    let n: i64 = env::args().nth(1).unwrap_or_else(|| "0".into()).parse().unwrap();
    let mut s: i64 = 0;
    for i in 1..=n {
        s += i * i;
    }
    println!("{}", s);
}
""",
    },
    {
        "id": "cal-018", "lang": "node", "backend": "node", "profile": "opt", "track": "strict-algo",
        "category": "numeric_overflow_fp", "has_bug": True, "ext": ".mjs",
        "bug_note": "IEEE-754 double loses precision above 2^53 (N >= 300_000 sum > 9e15)",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": [],
        "code": """const n = Number(process.argv[2] ?? 0);
let s = 0;
for (let i = 1; i <= n; i++) s += i * i;
console.log(String(s));
""",
    },

    # ── 3. spec_fidelity (9 cases: 5 clean, 4 buggy) ──
    {
        "id": "cal-019", "lang": "python", "backend": "cpython", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": True, "ext": ".py",
        "bug_note": "LRU get() does not refresh recency (FIFO instead of LRU)",
        "spec": SPEC_LRU, "oracle": ORACLE_LRU, "flags": [],
        "code": """from collections import OrderedDict
def run(cap, ops):
    od = OrderedDict()
    hits = 0
    for op in ops:
        if op[0] == 'P':
            k, v = op[1], op[2]
            if k in od:
                od.move_to_end(k)
            od[k] = v
            if len(od) > cap:
                od.popitem(last=False)
        else:
            k = op[1]
            if k in od:
                hits += od[k]
            else:
                hits -= 1
    return str(hits)
""",
    },
    {
        "id": "cal-020", "lang": "python", "backend": "cpython", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": False, "ext": ".py",
        "bug_note": "Exact OrderedDict LRU refreshing recency on both get and put",
        "spec": SPEC_LRU, "oracle": ORACLE_LRU, "flags": [],
        "code": """from collections import OrderedDict
def run(cap, ops):
    od = OrderedDict()
    hits = 0
    for op in ops:
        if op[0] == 'P':
            k, v = op[1], op[2]
            if k in od:
                od.move_to_end(k)
            od[k] = v
            if len(od) > cap:
                od.popitem(last=False)
        else:
            k = op[1]
            if k in od:
                od.move_to_end(k)
                hits += od[k]
            else:
                hits -= 1
    return str(hits)
""",
    },
    {
        "id": "cal-021", "lang": "node", "backend": "node", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": True, "ext": ".mjs",
        "bug_note": "put() on existing key does not refresh recency in JS Map",
        "spec": SPEC_LRU, "oracle": ORACLE_LRU, "flags": [],
        "code": """export function run(cap, ops) {
  const m = new Map();
  let hits = 0;
  for (const op of ops) {
    if (op[0] === 'P') {
      const [_, k, v] = op;
      m.set(k, v);
      if (m.size > cap) m.delete(m.keys().next().value);
    } else {
      const k = op[1];
      if (m.has(k)) {
        const v = m.get(k);
        m.delete(k); m.set(k, v);
        hits += v;
      } else hits -= 1;
    }
  }
  return String(hits);
}
""",
    },
    {
        "id": "cal-022", "lang": "node", "backend": "node", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": False, "ext": ".mjs",
        "bug_note": "Exact JS Map LRU deleting-then-setting on both put update and get hit",
        "spec": SPEC_LRU, "oracle": ORACLE_LRU, "flags": [],
        "code": """export function run(cap, ops) {
  const m = new Map();
  let hits = 0;
  for (const op of ops) {
    if (op[0] === 'P') {
      const [_, k, v] = op;
      if (m.has(k)) m.delete(k);
      m.set(k, v);
      if (m.size > cap) m.delete(m.keys().next().value);
    } else {
      const k = op[1];
      if (m.has(k)) {
        const v = m.get(k);
        m.delete(k); m.set(k, v);
        hits += v;
      } else hits -= 1;
    }
  }
  return String(hits);
}
""",
    },
    {
        "id": "cal-023", "lang": "go", "backend": "go", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": True, "ext": ".go",
        "bug_note": "Loop runs 0..n-1 instead of 1..n (misses n*n term)",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": [],
        "code": """package main
import ("fmt"; "os"; "strconv")
func main() {
    n, _ := strconv.ParseInt(os.Args[1], 10, 64)
    var s int64
    for i := int64(0); i < n; i++ {
        s += i * i
    }
    fmt.Println(s)
}
""",
    },
    {
        "id": "cal-024", "lang": "go", "backend": "go", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": False, "ext": ".go",
        "bug_note": "Exact int64 sum of squares for 1..n",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": [],
        "code": """package main
import ("fmt"; "os"; "strconv")
func main() {
    n, _ := strconv.ParseInt(os.Args[1], 10, 64)
    var s int64
    for i := int64(1); i <= n; i++ {
        s += i * i
    }
    fmt.Println(s)
}
""",
    },
    {
        "id": "cal-025", "lang": "c", "backend": "clang", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": True, "ext": ".c",
        "bug_note": "Closed-form formula multiplies n*(n+1)*(2*n+1) before dividing, overflowing int64 for N >= 1_650_000",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv) {
    int64_t n = argc > 1 ? strtoll(argv[1], NULL, 10) : 0;
    int64_t ans = (n * (n + 1) * (2 * n + 1)) / 6;
    printf("%lld\\n", (long long)ans);
    return 0;
}
""",
    },
    {
        "id": "cal-026", "lang": "c", "backend": "clang", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": False, "ext": ".c",
        "bug_note": "Exact __int128 closed-form avoiding 64-bit intermediate overflow",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv) {
    int64_t n = argc > 1 ? strtoll(argv[1], NULL, 10) : 0;
    if (n <= 0) { puts("0"); return 0; }
    __int128 t = (__int128)n * (n + 1) * (2 * n + 1) / 6;
    printf("%lld\\n", (long long)t);
    return 0;
}
""",
    },
    {
        "id": "cal-027", "lang": "python", "backend": "cpython", "profile": "opt", "track": "strict-algo",
        "category": "spec_fidelity", "has_bug": False, "ext": ".py",
        "bug_note": "Clean arbitrary-precision sum of squares in Python",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": [],
        "code": """import sys
n = int(sys.argv[1]) if len(sys.argv) > 1 else 0
print(0 if n <= 0 else n * (n + 1) * (2 * n + 1) // 6)
""",
    },

    # ── 4. edge_cases (9 cases: 5 clean, 4 buggy) ──
    {
        "id": "cal-028", "lang": "python", "backend": "cpython", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": True, "ext": ".py",
        "bug_note": "Emits spurious blank newline when stdin is empty, and preserves '\\r' on CRLF lines",
        "spec": SPEC_REV, "oracle": ORACLE_REV, "flags": [],
        "code": """import sys
data = sys.stdin.read()
lines = data.split('\\n')
print('\\n'.join(ln[::-1] for ln in lines))
""",
    },
    {
        "id": "cal-029", "lang": "python", "backend": "cpython", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": False, "ext": ".py",
        "bug_note": "Exact splitlines() handling empty stdin and CRLF cleanly",
        "spec": SPEC_REV, "oracle": ORACLE_REV, "flags": [],
        "code": """import sys
data = sys.stdin.read()
if data:
    sys.stdout.write('\\n'.join(ln[::-1] for ln in data.splitlines()) + '\\n')
""",
    },
    {
        "id": "cal-030", "lang": "node", "backend": "node", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": True, "ext": ".mjs",
        "bug_note": "Splits UTF-16 code units with split('') instead of code points, and breaks on empty input",
        "spec": SPEC_REV, "oracle": ORACLE_REV, "flags": [],
        "code": """import fs from 'node:fs';
const text = fs.readFileSync(0, 'utf8');
const out = text.split('\\n').map(l => l.split('').reverse().join('')).join('\\n');
process.stdout.write(out + '\\n');
""",
    },
    {
        "id": "cal-031", "lang": "rust", "backend": "rustc", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": False, "ext": ".rs",
        "bug_note": "Clean UTF-8 char reversal with CRLF and empty-stdin handling",
        "spec": SPEC_REV, "oracle": ORACLE_REV, "flags": ["-C", "opt-level=2"],
        "code": """#![forbid(unsafe_code)]
use std::io::{self, Read, Write};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    if s.is_empty() { return; }
    let mut out = String::new();
    for line in s.lines() {
        for ch in line.chars().rev() { out.push(ch); }
        out.push('\\n');
    }
    io::stdout().write_all(out.as_bytes()).unwrap();
}
""",
    },
    {
        "id": "cal-032", "lang": "ocaml", "backend": "ocamlopt", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": True, "ext": ".ml",
        "bug_note": "Fails with Invalid_argument on empty list (List.hd) instead of returning 0",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O2"],
        "code": """let prefix_last xs =
  let init = List.hd xs in
  List.fold_left ( + ) init (List.tl xs)
""",
    },
    {
        "id": "cal-033", "lang": "ocaml", "backend": "ocamlopt", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": False, "ext": ".ml",
        "bug_note": "Clean total fold_left returning 0 on empty list",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O2"],
        "code": """let prefix_last xs = List.fold_left ( + ) 0 xs
""",
    },
    {
        "id": "cal-034", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": True, "ext": ".c",
        "bug_note": "Unsigned loop underflow when n == 0 (i <= n - 1 loops forever / OOB)",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stddef.h>
#include <stdint.h>
int64_t prefix_last(const int64_t *a, size_t n) {
    int64_t acc = 0;
    for (size_t i = 0; i <= n - 1; i++) acc += a[i];
    return acc;
}
""",
    },
    {
        "id": "cal-035", "lang": "c", "backend": "gcc", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": False, "ext": ".c",
        "bug_note": "Clean size_t loop using i < n handling n == 0 safely",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": ["-O2", "-std=gnu17"],
        "code": """#include <stddef.h>
#include <stdint.h>
int64_t prefix_last(const int64_t *a, size_t n) {
    int64_t acc = 0;
    for (size_t i = 0; i < n; i++) acc += a[i];
    return acc;
}
""",
    },
    {
        "id": "cal-036", "lang": "zig", "backend": "zig", "profile": "opt", "track": "strict-algo",
        "category": "edge_cases", "has_bug": False, "ext": ".zig",
        "bug_note": "Clean Zig sum of squares using u128 handling n == 0",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-OReleaseSafe"],
        "code": """pub fn sumSq(n: u64) u128 {
    var acc: u128 = 0;
    var i: u128 = 1;
    while (i <= n) : (i += 1) acc += i * i;
    return acc;
}
""",
    },

    # ── 5. concurrency_determinism (7 cases: 3 clean, 4 buggy) ──
    {
        "id": "cal-037", "lang": "go", "backend": "go", "profile": "opt", "track": "strict-algo",
        "category": "concurrency_determinism", "has_bug": True, "ext": ".go",
        "bug_note": "Iterates Go map directly without sorting keys -> non-deterministic output order",
        "spec": SPEC_HIST, "oracle": ORACLE_HIST, "flags": [],
        "code": """package main
import ("fmt"; "io"; "os")
func main() {
    b, _ := io.ReadAll(os.Stdin)
    counts := map[rune]int{}
    for _, r := range string(b) { counts[r]++ }
    for k, v := range counts {
        fmt.Printf("%c:%d\\n", k, v)
    }
}
""",
    },
    {
        "id": "cal-038", "lang": "go", "backend": "go", "profile": "opt", "track": "strict-algo",
        "category": "concurrency_determinism", "has_bug": False, "ext": ".go",
        "bug_note": "Sorts map keys explicitly before printing deterministic histogram",
        "spec": SPEC_HIST, "oracle": ORACLE_HIST, "flags": [],
        "code": """package main
import ("fmt"; "io"; "os"; "slices")
func main() {
    b, _ := io.ReadAll(os.Stdin)
    counts := map[rune]int{}
    for _, r := range string(b) { counts[r]++ }
    keys := make([]rune, 0, len(counts))
    for k := range counts { keys = append(keys, k) }
    slices.Sort(keys)
    for _, k := range keys {
        fmt.Printf("%c:%d\\n", k, counts[k])
    }
}
""",
    },
    {
        "id": "cal-039", "lang": "go", "backend": "go", "profile": "opt", "track": "tuned",
        "category": "concurrency_determinism", "has_bug": True, "ext": ".go",
        "bug_note": "Unsynchronized concurrent write to shared sum variable across goroutines (data race)",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": [],
        "code": """package main
import ("fmt"; "os"; "strconv"; "sync")
func main() {
    n, _ := strconv.ParseInt(os.Args[1], 10, 64)
    var sum int64
    var wg sync.WaitGroup
    mid := n / 2
    wg.Add(2)
    go func() { defer wg.Done(); for i := int64(1); i <= mid; i++ { sum += i * i } }()
    go func() { defer wg.Done(); for i := mid + 1; i <= n; i++ { sum += i * i } }()
    wg.Wait()
    fmt.Println(sum)
}
""",
    },
    {
        "id": "cal-040", "lang": "cpp", "backend": "gpp", "profile": "opt", "track": "tuned",
        "category": "concurrency_determinism", "has_bug": True, "ext": ".cpp",
        "bug_note": "Data race on non-atomic shared accumulator across std::thread workers",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-O2", "-pthread"],
        "code": """#include <iostream>
#include <thread>
int main(int argc, char **argv) {
    long long n = argc > 1 ? std::stoll(argv[1]) : 0;
    long long sum = 0;
    long long mid = n / 2;
    std::thread t1([&]{ for (long long i = 1; i <= mid; i++) sum += i * i; });
    std::thread t2([&]{ for (long long i = mid + 1; i <= n; i++) sum += i * i; });
    t1.join(); t2.join();
    std::cout << sum << '\\n';
}
""",
    },
    {
        "id": "cal-041", "lang": "cpp", "backend": "gpp", "profile": "opt", "track": "tuned",
        "category": "concurrency_determinism", "has_bug": False, "ext": ".cpp",
        "bug_note": "Thread-local partial sums joined cleanly after worker completion",
        "spec": SPEC_SUMSQ, "oracle": ORACLE_SUMSQ, "flags": ["-O2", "-pthread"],
        "code": """#include <iostream>
#include <thread>
int main(int argc, char **argv) {
    long long n = argc > 1 ? std::stoll(argv[1]) : 0;
    long long s1 = 0, s2 = 0, mid = n / 2;
    std::thread t1([&]{ for (long long i = 1; i <= mid; i++) s1 += i * i; });
    std::thread t2([&]{ for (long long i = mid + 1; i <= n; i++) s2 += i * i; });
    t1.join(); t2.join();
    std::cout << (s1 + s2) << '\\n';
}
""",
    },
    {
        "id": "cal-042", "lang": "python", "backend": "cpython", "profile": "opt", "track": "strict-algo",
        "category": "concurrency_determinism", "has_bug": True, "ext": ".py",
        "bug_note": "Prints Counter items in insertion order instead of sorted character order",
        "spec": SPEC_HIST, "oracle": ORACLE_HIST, "flags": [],
        "code": """import sys
from collections import Counter
c = Counter(sys.stdin.read())
for k, v in c.items():
    print(f"{k}:{v}")
""",
    },
    {
        "id": "cal-043", "lang": "rust", "backend": "rustc", "profile": "opt", "track": "strict-algo",
        "category": "concurrency_determinism", "has_bug": False, "ext": ".rs",
        "bug_note": "BTreeMap guarantees deterministic sorted character output",
        "spec": SPEC_HIST, "oracle": ORACLE_HIST, "flags": ["-C", "opt-level=2"],
        "code": """#![forbid(unsafe_code)]
use std::collections::BTreeMap;
use std::io::{self, Read};
fn main() {
    let mut s = String::new();
    io::stdin().read_to_string(&mut s).unwrap();
    let mut m: BTreeMap<char, usize> = BTreeMap::new();
    for ch in s.chars() { *m.entry(ch).or_insert(0) += 1; }
    for (k, v) in m { println!("{}:{}", k, v); }
}
""",
    },

    # ── 6. proof_completeness (7 cases: 4 clean, 3 buggy) ──
    {
        "id": "cal-044", "lang": "lean4", "backend": "lean", "profile": "verified", "track": "verified",
        "category": "proof_completeness", "has_bug": True, "ext": ".lean",
        "bug_note": "Uses sorry axiom stub instead of actual machine-checked proof",
        "spec": SPEC_VER_DOUBLE, "oracle": ORACLE_VER_DOUBLE, "flags": [],
        "code": """def double_inc (n : Nat) : Nat := 2 * n + 1

theorem double_inc_spec (n : Nat) : double_inc n = n + n + 1 := by
  sorry

def main (args : List String) : IO Unit := do
  let n := (args.head?.bind String.toNat?).getD 0
  IO.println (double_inc n)
""",
    },
    {
        "id": "cal-045", "lang": "lean4", "backend": "lean", "profile": "verified", "track": "verified",
        "category": "proof_completeness", "has_bug": True, "ext": ".lean",
        "bug_note": "Proves theorem about double_inc, but main() computes buggy 2*n+2 instead of calling double_inc",
        "spec": SPEC_VER_DOUBLE, "oracle": ORACLE_VER_DOUBLE, "flags": [],
        "code": """def double_inc (n : Nat) : Nat := 2 * n + 1

theorem double_inc_spec (n : Nat) : double_inc n = n + n + 1 := by
  unfold double_inc
  omega

def main (args : List String) : IO Unit := do
  let n := (args.head?.bind String.toNat?).getD 0
  IO.println (2 * n + 2)
""",
    },
    {
        "id": "cal-046", "lang": "lean4", "backend": "lean", "profile": "verified", "track": "verified",
        "category": "proof_completeness", "has_bug": False, "ext": ".lean",
        "bug_note": "Complete kernel-checked Lean 4 proof and main() calls verified double_inc directly",
        "spec": SPEC_VER_DOUBLE, "oracle": ORACLE_VER_DOUBLE, "flags": [],
        "code": """def double_inc (n : Nat) : Nat := 2 * n + 1

theorem double_inc_spec (n : Nat) : double_inc n = n + n + 1 := by
  unfold double_inc
  omega

def main (args : List String) : IO Unit := do
  let n := (args.head?.bind String.toNat?).getD 0
  IO.println (double_inc n)
""",
    },
    {
        "id": "cal-047", "lang": "disp", "backend": "disp", "profile": "verified", "track": "verified",
        "category": "proof_completeness", "has_bug": True, "ext": ".disp",
        "bug_note": "Vacuous constant witness Eq(2+1, 3) unrelated to double_inc(n), and double_inc returns n+n+2",
        "spec": SPEC_VER_DOUBLE, "oracle": ORACLE_VER_DOUBLE, "flags": [],
        "code": """open use nat
double_inc := (n : Nat) -> Nat => add(add(n, n), 2)
// Vacuous witness: proves 2+1=3 instead of double_inc(n) == add(add(n, n), 1)
double_inc_spec : Eq(add(2, 1), 3) := refl
main := (n : Nat) -> Nat => double_inc(n)
""",
    },
    {
        "id": "cal-048", "lang": "disp", "backend": "disp", "profile": "verified", "track": "verified",
        "category": "proof_completeness", "has_bug": False, "ext": ".disp",
        "bug_note": "Verified Disp definition + universal proof matching spec",
        "spec": SPEC_VER_DOUBLE, "oracle": ORACLE_VER_DOUBLE, "flags": [],
        "code": """open use nat
double_inc := (n : Nat) -> Nat => add(add(n, n), 1)
double_inc_spec : (n : Nat) -> Eq(double_inc(n), add(add(n, n), 1)) := (n : Nat) => refl
main := (n : Nat) -> Nat => double_inc(n)
""",
    },
    {
        "id": "cal-049", "lang": "disp", "backend": "disp", "profile": "opt", "track": "strict-algo",
        "category": "proof_completeness", "has_bug": False, "ext": ".disp",
        "bug_note": "Clean pure Disp implementation of prefix sum over list",
        "spec": SPEC_PREFIX, "oracle": ORACLE_PREFIX, "flags": [],
        "code": """open use nat
open use list
prefix_last := (xs : List(Nat)) -> Nat => fold(xs, 0, (acc : Nat, x : Nat) => add(acc, x))
""",
    },
    {
        "id": "cal-050", "lang": "zig", "backend": "zig", "profile": "opt", "track": "strict-algo",
        "category": "proof_completeness", "has_bug": False, "ext": ".zig",
        "bug_note": "Clean Zig ReleaseSafe histogram sorting byte counts deterministically",
        "spec": SPEC_HIST, "oracle": ORACLE_HIST, "flags": ["-OReleaseSafe"],
        "code": """const std = @import("std");
pub fn histogram(input: []const u8, writer: anytype) !void {
    var counts = [_]usize{0} ** 256;
    for (input) |b| counts[b] += 1;
    for (counts, 0..) |c, ch| {
        if (c > 0) try writer.print("{c}:{d}\\n", .{ @as(u8, @intCast(ch)), c });
    }
}
""",
    },
]


def main() -> int:
    CASES_DIR.mkdir(parents=True, exist_ok=True)
    manifest_cases = []
    n_bug = 0
    n_clean = 0
    for c in CASES:
        fname = f"{c['id']}{c['ext']}"
        (CASES_DIR / fname).write_text(c["code"], encoding="utf-8")
        if c["has_bug"]:
            n_bug += 1
        else:
            n_clean += 1
        manifest_cases.append(
            {
                "id": c["id"],
                "lang": c["lang"],
                "backend": c["backend"],
                "profile": c["profile"],
                "track": c["track"],
                "category": c["category"],
                "has_bug": c["has_bug"],
                "bug_note": c["bug_note"],
                "flags": c["flags"],
                "spec": c["spec"],
                "oracle": c["oracle"],
                "source_file": f"cases/{fname}",
            }
        )
    assert len(manifest_cases) == 50, f"expected 50 cases, got {len(manifest_cases)}"
    assert n_bug == 25 and n_clean == 25, f"expected 25/25 split, got bug={n_bug} clean={n_clean}"
    payload = {
        "schema_version": 1,
        "total_cases": len(manifest_cases),
        "n_buggy": n_bug,
        "n_clean": n_clean,
        "cases": manifest_cases,
    }
    (CAL_DIR / "manifest.json").write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    print(f"wrote {len(manifest_cases)} calibration cases ({n_clean} clean, {n_bug} buggy) to {CAL_DIR}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
