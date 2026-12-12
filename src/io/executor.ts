/// General Cross-Platform IO-Supporting Executor (`src/io/executor.ts`).
///
/// Zero `node:*` imports — works identically in Node.js (Linux/macOS/Windows), browsers,
/// and deterministic test sandboxes. Executes BOTH:
///   1. Disp algebraic-effect (`Eff` / `Free`) programs (`executeDispEffTree`, `executeDispMain`),
///      supporting full kernel-checked `main : Eff io_row X` AND lightweight `lib/io.disp` /
///      `lib/search/eff.disp` computations against any `IoHost`.
///   2. WebAssembly modules (`executeWasmWithIo`) using WASI-preview1 (`wasi_snapshot_preview1`)
///      and Disp host-IO (`disp_io`) imports backed by the exact same `IoHost`.

import type { Tree } from "../eval/eager.js"
import type { Session } from "../eval/types.js"
import type { Decl } from "../compile.js"
import { elab, B, moduleCacheBySession } from "../elab/state.js"
import { stringToTree, treeToString, treePairFst, accTree } from "../elab/literals.js"
import { IoExitSignal, type IoHost } from "./host.js"

const ENC = new TextEncoder()
const DEC = new TextDecoder()

export interface DispIoResult {
  performed: number
  exit: Tree
  exitCode: number
}

export interface DispEffExecOptions {
  /** Optional declared effect row tree (checked via `label_in_row` when kernel is loaded). */
  row?: Tree
  /** Require closed arguments on every performed op (`is_closed` when kernel is loaded). Default: true. */
  checkClosed?: boolean
  /** Maximum number of IO operations before aborting (prevents runaway effect loops). */
  maxOps?: number
  /** Optional extra custom `(effect, op)` handlers extending the standard cross-platform op table. */
  extraOps?: Record<string, (arg: Tree, helpers: DispTreeCodec) => Promise<Tree>>
}

export interface DispTreeCodec {
  readonly session: Session<Tree>
  readonly leaf: Tree
  readonly unit: Tree
  encodeStr(s: string): Tree
  decodeStr(t: Tree): string
  encodeNat(n: number | bigint): Tree
  decodeNat(t: Tree): bigint
  encodeU64(v: bigint): Tree
  decodeU64(t: Tree): bigint
  encodeBool(b: boolean): Tree
  encodeList(items: Tree[]): Tree
  decodeList(t: Tree): Tree[]
  decodeBytes(t: Tree): Uint8Array
  encodeSome(v: Tree): Tree
  encodeNone(): Tree
  encodeOk(v: Tree): Tree
  encodeErr(msg: string): Tree
  decodePair(t: Tree): [Tree, Tree] | null
}

function makeCodec(session: Session<Tree>): DispTreeCodec {
  const leaf = session.leaf()
  const unit = session.fork(leaf, leaf)
  const boolTrue = leaf
  const boolFalse = session.stem(leaf)
  const strSome = stringToTree("Some")
  const strNone = stringToTree("None")
  const strOk = stringToTree("Ok")
  const strErr = stringToTree("Err")

  // Shared zero subtrees for depth 0..6 balanced U64 words (`lib/wasm/u64.disp`).
  const uZero: Tree[] = [boolFalse]
  for (let d = 1; d <= 6; d++) uZero.push(session.fork(uZero[d - 1]!, uZero[d - 1]!))

  const encodeWord = (v: bigint, depth: number): Tree => {
    if (v === 0n) return uZero[depth]!
    if (depth === 0) return (v & 1n) !== 0n ? boolTrue : boolFalse
    const shift = BigInt(1 << (depth - 1))
    const mask = (1n << shift) - 1n
    return session.fork(encodeWord(v & mask, depth - 1), encodeWord(v >> shift, depth - 1))
  }
  const decodeWord = (t: Tree, depth: number): bigint => {
    const c = session.classify!(t)
    if (depth === 0) return c.tag === "leaf" ? 1n : 0n
    if (c.tag !== "fork") return 0n
    const shift = BigInt(1 << (depth - 1))
    return decodeWord(c.left, depth - 1) | (decodeWord(c.right, depth - 1) << shift)
  }

  const encodeNat = (n: number | bigint): Tree => {
    let cur = leaf
    let k = typeof n === "bigint" ? n : BigInt(Math.max(0, Math.floor(n)))
    // Cap unary Peano encoding at 1_000_000 to avoid runaway allocation if a huge timestamp is passed;
    // large integers like epoch ms/u64 can also be decoded/encoded cleanly as strings or bounded nats.
    if (k > 1_000_000n) return stringToTree(k.toString())
    while (k > 0n) {
      cur = session.fork(leaf, cur)
      k--
    }
    return cur
  }
  const decodeNat = (t: Tree): bigint => {
    let cur = t
    let n = 0n
    for (let i = 0; i < 1_000_000; i++) {
      const c = session.classify!(cur)
      if (c.tag === "leaf") return n
      if (c.tag === "fork" && session.classify!(c.left).tag === "leaf") {
        n++
        cur = c.right
      } else {
        // Fallback: accept decimal string representation for >64-bit / large numbers
        try {
          const s = treeToString(t)
          if (/^\d+$/.test(s)) return BigInt(s)
        } catch {}
        return n
      }
    }
    return n
  }
  const encodeList = (items: Tree[]): Tree => {
    let cur = leaf
    for (let i = items.length - 1; i >= 0; i--) cur = session.fork(items[i]!, cur)
    return cur
  }
  const decodeList = (t: Tree): Tree[] => {
    const out: Tree[] = []
    let cur = t
    for (let i = 0; i < 4_000_000; i++) {
      const c = session.classify!(cur)
      if (c.tag !== "fork") break
      out.push(c.left)
      cur = c.right
    }
    return out
  }
  const decodeBytes = (t: Tree): Uint8Array => {
    const ws = session as unknown as { x86DecodeDispBytes?: (h: Tree) => Uint8Array }
    if (ws.x86DecodeDispBytes) return ws.x86DecodeDispBytes(t)
    const items = decodeList(t)
    const out = new Uint8Array(items.length)
    for (let i = 0; i < items.length; i++) out[i] = Number(decodeNat(items[i]!) & 0xffn)
    return out
  }
  const decodePair = (t: Tree): [Tree, Tree] | null => {
    const c = session.classify!(t)
    return c.tag === "fork" ? [c.left, c.right] : null
  }
  return {
    session,
    leaf,
    unit,
    encodeStr: s => stringToTree(s),
    decodeStr: t => treeToString(t),
    encodeNat,
    decodeNat,
    encodeU64: v => encodeWord(BigInt.asUintN(64, v), 6),
    decodeU64: t => decodeWord(t, 6),
    encodeBool: b => (b ? boolTrue : boolFalse),
    encodeList,
    decodeList,
    decodeBytes,
    encodeSome: v => session.fork(strSome, v),
    encodeNone: () => session.fork(strNone, leaf),
    encodeOk: v => session.fork(strOk, v),
    encodeErr: msg => session.fork(strErr, stringToTree(msg)),
    decodePair,
  }
}

function findExport(session: Session<Tree>, name: string): Tree | undefined {
  const cache = moduleCacheBySession.get(session)
  if (!cache) return undefined
  for (const e of cache.values()) {
    const i = e.fields?.indexOf(name) ?? -1
    if (i >= 0 && e.fieldTrees?.[i] != null) return e.fieldTrees[i]
  }
  return undefined
}

interface X86RuntimeSession {
  x86Supported?: () => boolean
  loadTernary?: (t: string) => Tree
  x86BenchCycles?: (
    bytes: Uint8Array,
    args: readonly bigint[],
    memInit?: readonly bigint[],
    opts?: { warmup?: number; samples?: number },
  ) => { value: string; medianCycles: number; samplesCollected: number }
  x86BenchTreeCycles?: (
    bytes: Uint8Array,
    tconsts: readonly number[],
    args: readonly number[],
    opts?: { memWords?: number; useMemo?: boolean; warmup?: number; samples?: number },
  ) => { status: number; valueHandle: number; medianCycles: number; samplesCollected: number }
  registerX86Morphism?: (
    fnHandle: number,
    bytes: Uint8Array,
    tconsts: readonly number[],
    arity: number,
    opts?: { isTree?: boolean; memWords?: number; useMemo?: boolean; certKind?: string },
  ) => boolean
}

/// Build the standard cross-platform `(effect/op) -> handler` table backed by `host`.
function buildStandardOpHandlers(
  host: IoHost,
  c: DispTreeCodec,
): Record<string, (arg: Tree) => Promise<Tree>> {
  const x86Sess = c.session as unknown as X86RuntimeSession
  const safeResult = async (fn: () => Promise<Tree>): Promise<Tree> => {
    try {
      return c.encodeOk(await fn())
    } catch (err) {
      // Never swallow capability or exit errors as ordinary IO errors!
      if (err instanceof IoExitSignal || (err instanceof Error && err.name === "IoCapabilityError")) throw err
      return c.encodeErr(err instanceof Error ? err.message : String(err))
    }
  }
  return {
    // ── Stdio ──
    "IO/print": async arg => { await host.print(c.decodeStr(arg)); return c.unit },
    "IO/eprint": async arg => { await host.eprint(c.decodeStr(arg)); return c.unit },
    "IO/write_stdout": async arg => {
      const n = await host.writeStdout(ENC.encode(c.decodeStr(arg)))
      return c.encodeNat(n)
    },
    "IO/read_line": async () => c.encodeStr(await host.readLine()),
    "IO/read_all": async () => c.encodeStr(await host.readStdinAll()),

    // ── Filesystem ──
    "FS/read_file": async arg => safeResult(async () => c.encodeStr(await host.readFile(c.decodeStr(arg)))),
    "FS/write_file": async arg => safeResult(async () => {
      const p = c.decodePair(arg)
      if (!p) throw new Error("FS/write_file expects pair(path, content)")
      await host.writeFile(c.decodeStr(p[0]), c.decodeStr(p[1]))
      return c.unit
    }),
    "FS/exists": async arg => c.encodeBool(await host.exists(c.decodeStr(arg))),
    "FS/list_dir": async arg => safeResult(async () => {
      const entries = await host.listDir(c.decodeStr(arg))
      return c.encodeList(entries.map(e => c.encodeStr(e)))
    }),
    "FS/mkdir": async arg => safeResult(async () => { await host.mkdir(c.decodeStr(arg)); return c.unit }),
    "FS/remove": async arg => safeResult(async () => { await host.remove(c.decodeStr(arg)); return c.unit }),
    "FS/rename": async arg => safeResult(async () => {
      const p = c.decodePair(arg)
      if (!p) throw new Error("FS/rename expects pair(src, dst)")
      if (!host.rename) throw new Error("FS/rename unsupported by host")
      await host.rename(c.decodeStr(p[0]), c.decodeStr(p[1]))
      return c.unit
    }),
    "FS/stat": async arg => safeResult(async () => {
      const st = await host.stat(c.decodeStr(arg))
      return c.session.fork(c.encodeStr(String(st.size)), c.encodeBool(st.isDir))
    }),

    // ── Clock ──
    "Clock/now_ms": async () => c.encodeStr(String(await host.nowMs())),
    "Clock/monotonic_ns": async () => c.encodeStr((await host.monotonicNs()).toString()),
    "Clock/rdtsc": async () => c.encodeStr((await host.monotonicNs()).toString()),
    "Clock/sleep_ms": async arg => { await host.sleepMs(Number(c.decodeNat(arg))); return c.unit },

    // ── Environment & Process ──
    "Env/get": async arg => {
      const v = await host.getEnv(c.decodeStr(arg))
      return v === null ? c.encodeNone() : c.encodeSome(c.encodeStr(v))
    },
    "Env/args": async () => c.encodeList((await host.args()).map(a => c.encodeStr(a))),
    "Env/cwd": async () => c.encodeStr(await host.cwd()),
    "Env/platform": async () => c.encodeStr(host.platformName),
    "Proc/exit": async arg => {
      const code = Number(c.decodeNat(arg))
      host.exit(code)
    },
    "Proc/exec": async arg => safeResult(async () => {
      const p1 = c.decodePair(arg)
      const p2 = p1 && c.decodePair(p1[1])
      if (!p1 || !p2) throw new Error("Proc/exec expects pair(cmd, pair(args, stdin))")
      if (!host.exec) throw new Error("Proc/exec unsupported by host")
      const cmd = c.decodeStr(p1[0])
      const argv = c.decodeList(p2[0]).map(x => c.decodeStr(x))
      const stdin = c.decodeStr(p2[1])
      const res = await host.exec(cmd, argv, stdin)
      return c.session.fork(
        c.encodeNat(Math.max(0, res.exitCode)),
        c.session.fork(c.encodeStr(res.stdout), c.encodeStr(res.stderr)),
      )
    }),

    // ── Randomness ──
    "Rand/u64": async () => c.encodeStr((await host.randomU64()).toString()),

    // ── Network ──
    "Net/http_get": async arg => safeResult(async () => {
      const res = await host.httpGet(c.decodeStr(arg))
      return c.session.fork(c.encodeNat(res.status), c.encodeStr(res.body))
    }),

    // ── Self-hosting Runtime x86 Ops (matches `lib/x86/elf64.disp` wire protocol) ──
    // GC hint from long-running pure-Disp loops; the hosted evaluators collect on their own.
    "Runtime/gc_tick": async () => c.unit,
    "Runtime/bench_x86": async arg => safeResult(async () => {
      if (!x86Sess.x86Supported?.() || !x86Sess.x86BenchCycles) {
        throw new Error("bench_x86 unavailable on this session")
      }
      const p = c.decodePair(arg)
      if (!p) throw new Error("Runtime/bench_x86 expects pair(code_bytes, word_args)")
      const bytes = c.decodeBytes(p[0])
      if (bytes.length === 0) throw new Error("empty")
      const words = c.decodeList(p[1]).map(w => c.decodeU64(w))
      const bench = x86Sess.x86BenchCycles(bytes, words, [], { warmup: 3, samples: 7 })
      const measuredCyc = BigInt(Math.max(1, Math.round(bench.medianCycles)))
      const cyc = host.recordTiming ? await host.recordTiming("bench_x86", measuredCyc) : measuredCyc
      return c.session.fork(c.encodeU64(BigInt(bench.value)), c.encodeU64(cyc))
    }),
    "Runtime/bench_x86_tree": async arg => safeResult(async () => {
      if (!x86Sess.x86Supported?.() || !x86Sess.x86BenchTreeCycles) {
        throw new Error("bench_x86_tree unavailable on this session")
      }
      const p1 = c.decodePair(arg)
      const p2 = p1 && c.decodePair(p1[1])
      if (!p1 || !p2) throw new Error("Runtime/bench_x86_tree expects pair(code_bytes, pair(tconsts, args))")
      const bytes = c.decodeBytes(p1[0])
      if (bytes.length === 0) throw new Error("empty")
      const tconsts = c.decodeList(p2[0]) as unknown as number[]
      const args = c.decodeList(p2[1]) as unknown as number[]
      const bench = x86Sess.x86BenchTreeCycles(bytes, tconsts, args, { warmup: 2, samples: 5, memWords: 256, useMemo: true })
      if (bench.status !== 0) throw new Error("trap")
      const measuredCyc = BigInt(Math.max(1, Math.round(bench.medianCycles)))
      const cyc = host.recordTiming ? await host.recordTiming("bench_x86_tree", measuredCyc) : measuredCyc
      return c.session.fork(bench.valueHandle as unknown as Tree, c.encodeU64(cyc))
    }),
    "Runtime/install_x86": async arg => safeResult(async () => {
      if (!x86Sess.x86Supported?.() || !x86Sess.registerX86Morphism) {
        throw new Error("install_x86 unavailable on this session")
      }
      const p1 = c.decodePair(arg)
      const p2 = p1 && c.decodePair(p1[1])
      const p3 = p2 && c.decodePair(p2[1])
      const p4 = p3 && c.decodePair(p3[1])
      if (!p1 || !p2 || !p3 || !p4) {
        throw new Error("Runtime/install_x86 expects pair(fn_handle, pair(code_bytes, pair(tconsts, pair(arity, cert_kind))))")
      }
      const fnHandle = p1[0] as unknown as number
      const bytes = c.decodeBytes(p2[0])
      if (bytes.length === 0) throw new Error("empty")
      const tconsts = c.decodeList(p3[0]) as unknown as number[]
      const arity = Number(c.decodeNat(p4[0]))
      const certKind = c.decodeStr(p4[1]) || "kernel-certified"
      const ok = x86Sess.registerX86Morphism(fnHandle, bytes, tconsts, arity, { isTree: true, memWords: 256, useMemo: true, certKind })
      if (!ok) throw new Error("registerX86Morphism rejected view")
      return c.unit
    }),
    "Runtime/read_profile": async () => {
      const raw = host.readProfileSnapshot ? await host.readProfileSnapshot() : ""
      if (!raw) return c.leaf
      try {
        const parsed = JSON.parse(raw) as {
          schemaVersion?: number
          defs?: Record<string, { name?: string; sourcePath?: string; calls?: number; inclusiveSteps?: number }>
          traces?: Record<string, string[][]>
        }
        if (parsed.schemaVersion !== 1 || !parsed.defs || typeof parsed.defs !== "object") return c.leaf
        const ranked = Object.entries(parsed.defs)
          .map(([k, d]) => {
            const name = d.name ?? k
            const calls = Number(d.calls ?? 0)
            const inclusiveSteps = Number(d.inclusiveSteps ?? 0)
            const stepsPerCall = calls > 0 ? inclusiveSteps / calls : 0
            const deltaNs = Math.max(0, stepsPerCall * 75 - 40)
            const savingsUs = Math.min(50_000, Math.max(0, Math.round((calls * deltaNs) / 1000)))
            return {
              name,
              sourcePath: d.sourcePath ?? "",
              calls: Math.min(50_000, Math.max(0, Math.round(calls))),
              inclusiveSteps,
              savingsUs,
              traces: parsed.traces?.[name] ?? [],
            }
          })
          .filter(r => r.calls > 0)
          .sort((a, b) => b.savingsUs - a.savingsUs || b.inclusiveSteps - a.inclusiveSteps)
          .slice(0, 32)
        const rows: Tree[] = []
        for (const r of ranked) {
          const traceTuples: Tree[] = []
          if (x86Sess.loadTernary) {
            for (const tup of r.traces) {
              try {
                traceTuples.push(c.encodeList(tup.map(t => x86Sess.loadTernary!(t))))
              } catch {}
            }
          }
          rows.push(
            c.session.fork(
              c.encodeStr(r.name),
              c.session.fork(
                c.encodeStr(r.sourcePath),
                c.session.fork(
                  c.encodeNat(r.calls),
                  c.session.fork(c.encodeNat(r.savingsUs), c.encodeList(traceTuples)),
                ),
              ),
            ),
          )
        }
        return c.encodeList(rows)
      } catch {
        return c.leaf
      }
    },
  }
}

/// Execute any Disp `Eff` computation tree (`Pure(v)` | `Op(op, pair(arg, k))`) against `host`.
/// Accepts BOTH record-shaped op values (`op.label = pair(eff, op)`) and direct `pair(eff, op)`
/// tags (as produced by `lib/io.disp` and `lib/search/eff.disp`).
export async function executeDispEffTree(
  session: Session<Tree>,
  rootTree: Tree,
  host: IoHost,
  opts: DispEffExecOptions = {},
): Promise<DispIoResult> {
  const prevCs = elab.cs
  elab.cs = session
  try {
    const codec = makeCodec(session)
    const isTrue = (h: Tree) => session.classify!(h).tag === "leaf"
    const fork = (h: Tree) => {
      const c = session.classify!(h)
      return c.tag === "fork" ? c : null
    }
    const labelInRow = opts.row != null ? findExport(session, "label_in_row") : undefined
    const isClosed = opts.checkClosed !== false ? findExport(session, "is_closed") : undefined
    const maxOps = opts.maxOps ?? 1_000_000

    const handlers = buildStandardOpHandlers(host, codec)
    if (opts.extraOps) {
      for (const [k, fn] of Object.entries(opts.extraOps)) {
        handlers[k] = arg => fn(arg, codec)
      }
    }

    const strPure = stringToTree("Pure")
    const strOp = stringToTree("Op")

    const decodeLabel = (opNode: Tree): { eff: string; op: string; effTree: Tree } => {
      // First check if opNode is already a direct pair(strEff, strOp) (lib/io.disp / lib/search/eff.disp)
      const direct = fork(opNode)
      if (direct) {
        try {
          const eff = treeToString(direct.left)
          const op = treeToString(direct.right)
          if (eff.length > 0 && op.length > 0 && /^[A-Za-z_][A-Za-z0-9_]*$/.test(eff) && /^[A-Za-z_][A-Za-z0-9_]*$/.test(op)) {
            return { eff, op, effTree: direct.left }
          }
        } catch {}
      }
      // Otherwise read record field `op.label` (std/effect.disp)
      const lbl = session.apply(opNode, accTree("label"), B())
      const lp = fork(lbl)
      if (!lp) throw new Error("io-executor: unreadable op label")
      return { eff: treeToString(lp.left), op: treeToString(lp.right), effTree: lp.left }
    }

    let cur = rootTree
    let performed = 0
    for (;;) {
      const node = fork(cur)
      if (!node) throw new Error("driver: program node is not Pure/Op (main did not evaluate to a computation)")
      if (session.equal!(node.left, strPure)) return { performed, exit: node.right, exitCode: 0 }
      if (!session.equal!(node.left, strOp)) throw new Error("driver: unknown program node tag")
      if (performed >= maxOps) throw new Error(`io-executor: exceeded maxOps limit (${maxOps})`)

      const p1 = fork(node.right)
      const p2 = p1 && fork(p1.right)
      if (!p1 || !p2) throw new Error("driver: malformed Op node")
      const opNode = p1.left
      const arg = p2.left
      const k = p2.right

      const { eff, op, effTree } = decodeLabel(opNode)
      const fullKey = `${eff}/${op}`

      if (labelInRow && opts.row != null && !isTrue(session.apply(session.apply(labelInRow, effTree, B()), opts.row, B()))) {
        throw new Error(`driver: op ${fullKey} is outside main's declared row`)
      }
      if (isClosed && !isTrue(session.apply(isClosed, arg, B()))) {
        throw new Error(`driver: op ${fullKey} carries an open value (a checking artifact leaked to the boundary)`)
      }

      const handler = handlers[fullKey]
      if (!handler) throw new Error(`driver: no host handler for op ${fullKey}`)

      let resp: Tree
      try {
        resp = await handler(arg)
      } catch (err) {
        if (err instanceof IoExitSignal) {
          return { performed: performed + 1, exit: codec.encodeNat(err.exitCode), exitCode: err.exitCode }
        }
        throw err
      }
      performed++
      cur = session.apply(k, resp, B())
    }
  } finally {
    await host.close?.()
    elab.cs = prevCs
  }
}

/// Find `main` in elaborated declarations.
export function findMainDecl(decls: Decl[]): Extract<Decl, { kind: "Def" }> | undefined {
  const d = decls.find(x => x.kind === "Def" && x.name === "main")
  return d && d.kind === "Def" ? d : undefined
}

/// Execute a kernel-checked `main : Eff io_row X` export against any cross-platform `IoHost`.
/// Preserves the exact static + operational soundness contract of `src/driver.ts`.
export async function executeDispMain(
  session: Session<Tree>,
  decls: Decl[],
  host: IoHost,
  opts: { allowUntypedMain?: boolean; maxOps?: number; extraOps?: DispEffExecOptions["extraOps"] } = {},
): Promise<DispIoResult> {
  const main = findMainDecl(decls)
  if (!main) throw new Error("driver: no `main` export in this file")
  if (main.type == null && !opts.allowUntypedMain) {
    throw new Error("driver: `main` must carry an Eff annotation (main : Eff io_row X := ...)")
  }

  let row: Tree | undefined
  if (main.type != null) {
    const prevCs = elab.cs
    elab.cs = session
    try {
      const leaf = session.leaf()
      const fork = (h: Tree) => {
        const c = session.classify!(h)
        return c.tag === "fork" ? c : null
      }
      const sigOf = (t: Tree | undefined) => (t == null ? null : treePairFst(session.apply(session.apply(t, leaf, B()), leaf, B())))
      const mainSig = treePairFst(main.type)
      const effExport = findExport(session, "Eff")
      const ioExport = findExport(session, "IO")
      const effSig = sigOf(effExport)
      const isLegacyEff = mainSig != null && effSig != null && session.equal!(mainSig, effSig)

      // Also recognize checked `lib/io.disp` `IO(A)` / `lib/search/eff.disp` `Eff(A)` (`Sigma` tag family).
      const sigmaTagPred = (ty: Tree): Tree | null => {
        const w1 = fork(ty)
        const w2 = w1 && fork(w1.right)
        return w2 ? w2.left : null
      }
      const matchesUnaryIo = (ctor: Tree | undefined): boolean => {
        if (!ctor) return false
        const sample = session.apply(ctor, leaf, B())
        const sHead = treePairFst(sample)
        const sPred = sigmaTagPred(sample)
        const mPred = sigmaTagPred(main.type!)
        return sHead != null && mainSig != null && sPred != null && mPred != null
          && session.equal!(mainSig, sHead) && session.equal!(mPred, sPred)
      }
      const isCheckedIo = !isLegacyEff && (matchesUnaryIo(ioExport) || matchesUnaryIo(effExport))

      if (!isLegacyEff && !isCheckedIo && !opts.allowUntypedMain) {
        throw new Error("driver: `main`'s annotation is not an IO/Eff type (open lib/io.disp and annotate main : IO(Unit))")
      }
      if (isLegacyEff) {
        const w1 = fork(main.type)
        const w2 = w1 && fork(w1.right)
        if (!w2) throw new Error("driver: cannot read main's type metadata")
        const rp = session.apply(w2.right, accTree("recognizer_params"), B())
        row = session.apply(rp, accTree("row"), B())

        const paramApply = findExport(session, "param_apply")
        const okTree = findExport(session, "Ok")
        const trueTree = findExport(session, "true")
        if (paramApply && okTree && trueTree) {
          const verdict = session.apply(session.apply(paramApply, main.type, B()), main.tree, B())
          if (!session.equal!(verdict, session.apply(okTree, trueTree, B()))) {
            throw new Error("driver: main does not inhabit its declared Eff type (the kernel's deep row certificate failed)")
          }
        }
      } else if (isCheckedIo) {
        const checkFn = findExport(session, "check")
        const checkDepth = findExport(session, "CHECK_DEPTH")
        const checkFuel = findExport(session, "CHECK_FUEL")
        const trueTree = findExport(session, "true")
        if (checkFn && checkDepth && checkFuel && trueTree) {
          let v = session.apply(checkFn, checkDepth, B())
          v = session.apply(v, checkFuel, B())
          v = session.apply(v, main.type, B())
          v = session.apply(v, main.tree, B())
          if (!session.equal!(v, trueTree)) {
            throw new Error("driver: main does not inhabit its declared IO/Eff type (rejected by core/kernel.disp)")
          }
        }
      }
    } finally {
      elab.cs = prevCs
    }
  }

  return executeDispEffTree(session, main.tree, host, {
    row,
    checkClosed: true,
    maxOps: opts.maxOps,
    extraOps: opts.extraOps,
  })
}

// ─── Cross-Platform WebAssembly + WASI-preview1 + Disp-IO Executor ───────────

export interface WasmIoResult {
  exitCode: number
  returnValue: bigint | number | undefined
  exports: WebAssembly.Exports
}

/// Execute any `.wasm` module (standard WASI preview1 `_start`, or Disp `run` export) backed by
/// ANY cross-platform `IoHost` (`NodeIoHost`, `MemoryIoHost`, `RecordingIoHost`, `ReplayIoHost`).
///
/// Pre-snapshots async host data (args, env, random entropy, clock epoch) before synchronous Wasm
/// execution and flushes buffered stdout/stderr writes into `host` on completion, so the exact
/// same `.wasm` binary runs cleanly on Node.js (Linux/macOS/Windows) AND browsers with zero JSPI!
export async function executeWasmWithIo(
  wasmBytes: Uint8Array,
  host: IoHost,
  opts: {
    entry?: string
    args?: (number | bigint)[]
    stdinBytes?: Uint8Array
    extraImports?: WebAssembly.Imports
  } = {},
): Promise<WasmIoResult> {
  // Pre-fetch async metadata cleanly (capability errors stay lazy until the Wasm module calls them!)
  let cachedArgs: string[] | null = null
  let cachedEnv: [string, string][] | null = null
  let baseNowMs = 0
  let baseMonoNs = 0n
  let preRand: Uint8Array = new Uint8Array(0)
  let randOff = 0
  try { baseNowMs = await host.nowMs() } catch {}
  try { baseMonoNs = await host.monotonicNs() } catch {}
  try { cachedArgs = await host.args() } catch {}
  try {
    const e = await host.allEnv()
    cachedEnv = Object.entries(e)
  } catch {}
  try { preRand = await host.randomBytes(256) } catch {}

  const stdinBuf = opts.stdinBytes ?? new Uint8Array(0)
  let stdinPos = 0
  const pendingWrites: { fd: 1 | 2; bytes: Uint8Array }[] = []

  let memory: WebAssembly.Memory | null = null
  const getView = () => {
    if (!memory) throw new Error("wasm-io: module does not export `memory`")
    return { u8: new Uint8Array(memory.buffer), dv: new DataView(memory.buffer) }
  }

  const ERRNO_SUCCESS = 0
  const ERRNO_BADF = 8
  const ERRNO_ACCES = 2

  const wasiPreview1 = {
    fd_write(fd: number, iovsPtr: number, iovsLen: number, nwrittenPtr: number): number {
      if (fd !== 1 && fd !== 2) return ERRNO_BADF
      const { u8, dv } = getView()
      let total = 0
      for (let i = 0; i < iovsLen; i++) {
        const ptr = dv.getUint32(iovsPtr + i * 8, true)
        const len = dv.getUint32(iovsPtr + i * 8 + 4, true)
        const slice = u8.slice(ptr, ptr + len)
        pendingWrites.push({ fd: fd as 1 | 2, bytes: slice })
        total += len
      }
      dv.setUint32(nwrittenPtr, total, true)
      return ERRNO_SUCCESS
    },
    fd_read(fd: number, iovsPtr: number, iovsLen: number, nreadPtr: number): number {
      if (fd !== 0) return ERRNO_BADF
      const { u8, dv } = getView()
      let total = 0
      for (let i = 0; i < iovsLen && stdinPos < stdinBuf.length; i++) {
        const ptr = dv.getUint32(iovsPtr + i * 8, true)
        const len = dv.getUint32(iovsPtr + i * 8 + 4, true)
        const take = Math.min(len, stdinBuf.length - stdinPos)
        u8.set(stdinBuf.subarray(stdinPos, stdinPos + take), ptr)
        stdinPos += take
        total += take
      }
      dv.setUint32(nreadPtr, total, true)
      return ERRNO_SUCCESS
    },
    clock_time_get(clockId: number, _precision: bigint, timePtr: number): number {
      const { dv } = getView()
      const ns = clockId === 0 ? BigInt(baseNowMs) * 1_000_000n : baseMonoNs
      dv.setBigUint64(timePtr, ns, true)
      return ERRNO_SUCCESS
    },
    random_get(bufPtr: number, bufLen: number): number {
      if (preRand.length === 0) return ERRNO_ACCES
      const { u8 } = getView()
      for (let i = 0; i < bufLen; i++) {
        u8[bufPtr + i] = preRand[randOff % preRand.length]!
        randOff++
      }
      return ERRNO_SUCCESS
    },
    args_sizes_get(argcPtr: number, argvBufSizePtr: number): number {
      if (!cachedArgs) return ERRNO_ACCES
      const { dv } = getView()
      const totalBytes = cachedArgs.reduce((s, a) => s + ENC.encode(a).length + 1, 0)
      dv.setUint32(argcPtr, cachedArgs.length, true)
      dv.setUint32(argvBufSizePtr, totalBytes, true)
      return ERRNO_SUCCESS
    },
    args_get(argvPtr: number, argvBufPtr: number): number {
      if (!cachedArgs) return ERRNO_ACCES
      const { u8, dv } = getView()
      let bufOff = argvBufPtr
      for (let i = 0; i < cachedArgs.length; i++) {
        dv.setUint32(argvPtr + i * 4, bufOff, true)
        const b = ENC.encode(cachedArgs[i]!)
        u8.set(b, bufOff)
        u8[bufOff + b.length] = 0
        bufOff += b.length + 1
      }
      return ERRNO_SUCCESS
    },
    environ_sizes_get(countPtr: number, bufSizePtr: number): number {
      if (!cachedEnv) return ERRNO_ACCES
      const { dv } = getView()
      const totalBytes = cachedEnv.reduce((s, [k, v]) => s + ENC.encode(`${k}=${v}`).length + 1, 0)
      dv.setUint32(countPtr, cachedEnv.length, true)
      dv.setUint32(bufSizePtr, totalBytes, true)
      return ERRNO_SUCCESS
    },
    environ_get(envPtr: number, envBufPtr: number): number {
      if (!cachedEnv) return ERRNO_ACCES
      const { u8, dv } = getView()
      let bufOff = envBufPtr
      for (let i = 0; i < cachedEnv.length; i++) {
        dv.setUint32(envPtr + i * 4, bufOff, true)
        const b = ENC.encode(`${cachedEnv[i]![0]}=${cachedEnv[i]![1]}`)
        u8.set(b, bufOff)
        u8[bufOff + b.length] = 0
        bufOff += b.length + 1
      }
      return ERRNO_SUCCESS
    },
    proc_exit(code: number): never {
      throw new IoExitSignal(code)
    },
  }

  const dispIo = {
    print_str(ptr: number, len: number): void {
      const { u8 } = getView()
      pendingWrites.push({ fd: 1, bytes: ENC.encode(DEC.decode(u8.subarray(ptr, ptr + len)) + "\n") })
    },
    eprint_str(ptr: number, len: number): void {
      const { u8 } = getView()
      pendingWrites.push({ fd: 2, bytes: ENC.encode(DEC.decode(u8.subarray(ptr, ptr + len)) + "\n") })
    },
    now_ms(): bigint {
      return BigInt(baseNowMs)
    },
    random_u64(): bigint {
      if (preRand.length < 8) return 0n
      const dv = new DataView(preRand.buffer, preRand.byteOffset, preRand.byteLength)
      const v = dv.getBigUint64(randOff % (preRand.length - 7), true)
      randOff += 8
      return v
    },
  }

  const imports: WebAssembly.Imports = {
    wasi_snapshot_preview1: wasiPreview1,
    disp_io: dispIo,
    ...(opts.extraImports ?? {}),
  }

  const mod = new WebAssembly.Module(wasmBytes as unknown as BufferSource)
  const inst = new WebAssembly.Instance(mod, imports)
  if (inst.exports.memory instanceof WebAssembly.Memory) {
    memory = inst.exports.memory
  } else if (opts.extraImports?.env && (opts.extraImports.env as Record<string, unknown>).memory instanceof WebAssembly.Memory) {
    memory = (opts.extraImports.env as Record<string, unknown>).memory as WebAssembly.Memory
  }

  const entryName = opts.entry ?? (typeof inst.exports._start === "function" ? "_start" : "run")
  const entryFn = inst.exports[entryName]
  if (typeof entryFn !== "function") {
    throw new Error(`wasm-io: entry export '${entryName}' not found`)
  }

  let exitCode = 0
  let returnValue: bigint | number | undefined
  try {
    returnValue = (entryFn as (...xs: (number | bigint)[]) => bigint | number | undefined)(...(opts.args ?? []))
  } catch (err) {
    if (err instanceof IoExitSignal) {
      exitCode = err.exitCode
    } else {
      throw err
    }
  } finally {
    // Flush all captured Wasm stdio writes through the capability-guarded `IoHost`!
    for (const w of pendingWrites) {
      if (w.fd === 1) await host.writeStdout(w.bytes)
      else await host.writeStderr(w.bytes)
    }
  }

  return { exitCode, returnValue, exports: inst.exports }
}
