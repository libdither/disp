/// Deterministic in-memory cross-platform `IoHost` (`src/io/memory.ts`).
///
/// Zero `node:*` dependencies — runs identically on Linux, macOS, Windows, browsers, and tests.
/// Provides a virtual POSIX filesystem, scripted stdin, captured stdout/stderr, virtual clock,
/// seeded xorshift64* PRNG, virtual env/args, and mocked HTTP table.

import {
  IoExitSignal,
  normalizeVirtualPath,
  type IoExecResult,
  type IoFileStat,
  type IoHost,
  type IoHttpResponse,
  type IoPlatform,
} from "./host.js"

const ENC = new TextEncoder()
const DEC = new TextDecoder()

export interface MemoryIoHostOptions {
  platformName?: IoPlatform
  cwd?: string
  args?: string[]
  env?: Record<string, string>
  stdinLines?: string[]
  files?: Record<string, string | Uint8Array>
  nowMs?: number
  seed?: bigint
  httpTable?: Record<string, IoHttpResponse | string>
  execHandler?: (cmd: string, args: string[], stdin: string) => IoExecResult | Promise<IoExecResult>
  profileJson?: string | (() => string | Promise<string>)
}

export class MemoryIoHost implements IoHost {
  readonly platformName: IoPlatform
  readonly stdoutChunks: Uint8Array[] = []
  readonly stderrChunks: Uint8Array[] = []
  #cwd: string
  #args: string[]
  #env: Record<string, string>
  #stdinLines: string[]
  #stdinCursor = 0
  #files = new Map<string, { bytes: Uint8Array; mtimeMs: number }>()
  #dirs = new Set<string>(["/"])
  #nowMs: number
  #monoNs = 0n
  #rngState: bigint
  #httpTable = new Map<string, IoHttpResponse>()
  #execHandler?: (cmd: string, args: string[], stdin: string) => IoExecResult | Promise<IoExecResult>
  #profileJson?: string | (() => string | Promise<string>)

  constructor(opts: MemoryIoHostOptions = {}) {
    this.platformName = opts.platformName ?? "memory"
    this.#cwd = normalizeVirtualPath(opts.cwd ?? "/")
    this.#ensureDirAncestors(this.#cwd)
    this.#args = [...(opts.args ?? ["disp"])]
    this.#env = { ...(opts.env ?? {}) }
    this.#stdinLines = [...(opts.stdinLines ?? [])]
    this.#nowMs = opts.nowMs ?? 1_700_000_000_000
    this.#rngState = (opts.seed ?? 0x9e3779b97f4a7c15n) || 1n
    this.#execHandler = opts.execHandler
    this.#profileJson = opts.profileJson
    if (opts.files) {
      for (const [k, v] of Object.entries(opts.files)) {
        const p = this.#resolve(k)
        const bytes = typeof v === "string" ? ENC.encode(v) : new Uint8Array(v)
        this.#ensureParentDirs(p)
        this.#files.set(p, { bytes, mtimeMs: this.#nowMs })
      }
    }
    if (opts.httpTable) {
      for (const [u, r] of Object.entries(opts.httpTable)) {
        this.#httpTable.set(u, typeof r === "string" ? { status: 200, body: r } : r)
      }
    }
  }

  get stdoutText(): string {
    return DEC.decode(concatBytes(this.stdoutChunks))
  }
  get stderrText(): string {
    return DEC.decode(concatBytes(this.stderrChunks))
  }

  #resolve(p: string): string {
    const norm = normalizeVirtualPath(p)
    if (norm.startsWith("/")) return norm
    return normalizeVirtualPath(this.#cwd === "/" ? `/${norm}` : `${this.#cwd}/${norm}`)
  }

  #ensureDirAncestors(dir: string): void {
    const parts = dir.split("/").filter(Boolean)
    let cur = ""
    this.#dirs.add("/")
    for (const part of parts) {
      cur += "/" + part
      this.#dirs.add(cur)
    }
  }

  #ensureParentDirs(filePath: string): void {
    const idx = filePath.lastIndexOf("/")
    if (idx > 0) this.#ensureDirAncestors(filePath.slice(0, idx))
  }

  #nextU64(): bigint {
    // xorshift64* (deterministic across all JS runtimes)
    let x = BigInt.asUintN(64, this.#rngState)
    x ^= x >> 12n
    x = BigInt.asUintN(64, x ^ (x << 25n))
    x ^= x >> 27n
    this.#rngState = x || 1n
    return BigInt.asUintN(64, x * 0x2545f4914f6cdd1dn)
  }

  async print(text: string): Promise<void> {
    this.stdoutChunks.push(ENC.encode(text + "\n"))
  }
  async eprint(text: string): Promise<void> {
    this.stderrChunks.push(ENC.encode(text + "\n"))
  }
  async writeStdout(bytes: Uint8Array): Promise<number> {
    const copy = new Uint8Array(bytes)
    this.stdoutChunks.push(copy)
    return copy.length
  }
  async writeStderr(bytes: Uint8Array): Promise<number> {
    const copy = new Uint8Array(bytes)
    this.stderrChunks.push(copy)
    return copy.length
  }
  async readLine(): Promise<string> {
    if (this.#stdinCursor >= this.#stdinLines.length) return ""
    return this.#stdinLines[this.#stdinCursor++]!
  }
  async readStdinAll(): Promise<string> {
    const rest = this.#stdinLines.slice(this.#stdinCursor).join("\n")
    this.#stdinCursor = this.#stdinLines.length
    return rest
  }

  async readFile(path: string): Promise<string> {
    return DEC.decode(await this.readBytes(path))
  }
  async writeFile(path: string, content: string): Promise<void> {
    return this.writeBytes(path, ENC.encode(content))
  }
  async readBytes(path: string): Promise<Uint8Array> {
    const p = this.#resolve(path)
    const entry = this.#files.get(p)
    if (!entry) throw new Error(`ENOENT: no such file '${p}'`)
    return new Uint8Array(entry.bytes)
  }
  async writeBytes(path: string, bytes: Uint8Array): Promise<void> {
    const p = this.#resolve(path)
    this.#ensureParentDirs(p)
    this.#files.set(p, { bytes: new Uint8Array(bytes), mtimeMs: this.#nowMs })
  }
  async exists(path: string): Promise<boolean> {
    const p = this.#resolve(path)
    return this.#files.has(p) || this.#dirs.has(p)
  }
  async listDir(path: string): Promise<string[]> {
    const p = this.#resolve(path)
    if (!this.#dirs.has(p)) throw new Error(`ENOENT: no such directory '${p}'`)
    const prefix = p === "/" ? "/" : p + "/"
    const out = new Set<string>()
    for (const k of this.#files.keys()) {
      if (k.startsWith(prefix)) {
        const rest = k.slice(prefix.length)
        const slash = rest.indexOf("/")
        out.add(slash < 0 ? rest : rest.slice(0, slash))
      }
    }
    for (const d of this.#dirs) {
      if (d !== p && d.startsWith(prefix)) {
        const rest = d.slice(prefix.length)
        const slash = rest.indexOf("/")
        out.add(slash < 0 ? rest : rest.slice(0, slash))
      }
    }
    return [...out].sort()
  }
  async mkdir(path: string): Promise<void> {
    this.#ensureDirAncestors(this.#resolve(path))
  }
  async remove(path: string): Promise<void> {
    const p = this.#resolve(path)
    if (this.#files.delete(p)) return
    if (p !== "/" && this.#dirs.has(p)) {
      const prefix = p + "/"
      for (const k of [...this.#files.keys()]) if (k.startsWith(prefix)) this.#files.delete(k)
      for (const d of [...this.#dirs]) if (d === p || d.startsWith(prefix)) this.#dirs.delete(d)
      return
    }
    throw new Error(`ENOENT: no such path '${p}'`)
  }
  async rename(src: string, dst: string): Promise<void> {
    const s = this.#resolve(src)
    const d = this.#resolve(dst)
    const entry = this.#files.get(s)
    if (!entry) throw new Error(`ENOENT: no such file '${s}'`)
    this.#ensureParentDirs(d)
    this.#files.set(d, { bytes: new Uint8Array(entry.bytes), mtimeMs: this.#nowMs })
    this.#files.delete(s)
  }
  async stat(path: string): Promise<IoFileStat> {
    const p = this.#resolve(path)
    const f = this.#files.get(p)
    if (f) return { size: f.bytes.length, isFile: true, isDir: false, mtimeMs: f.mtimeMs }
    if (this.#dirs.has(p)) return { size: 0, isFile: false, isDir: true, mtimeMs: this.#nowMs }
    throw new Error(`ENOENT: no such path '${p}'`)
  }

  async nowMs(): Promise<number> {
    return this.#nowMs
  }
  async monotonicNs(): Promise<bigint> {
    this.#monoNs += 1_000n
    return this.#monoNs
  }
  async sleepMs(ms: number): Promise<void> {
    const delta = Math.max(0, Math.floor(ms))
    this.#nowMs += delta
    this.#monoNs += BigInt(delta) * 1_000_000n
  }

  async getEnv(key: string): Promise<string | null> {
    return Object.prototype.hasOwnProperty.call(this.#env, key) ? this.#env[key]! : null
  }
  async allEnv(): Promise<Record<string, string>> {
    return { ...this.#env }
  }
  async args(): Promise<string[]> {
    return [...this.#args]
  }
  async cwd(): Promise<string> {
    return this.#cwd
  }
  exit(code: number): never {
    throw new IoExitSignal(code)
  }
  async exec(cmd: string, args: string[], stdin: string): Promise<IoExecResult> {
    if (!this.#execHandler) throw new Error(`memory-io: no execHandler configured for '${cmd}'`)
    return await this.#execHandler(cmd, args, stdin)
  }

  async randomU64(): Promise<bigint> {
    return this.#nextU64()
  }
  async randomBytes(length: number): Promise<Uint8Array> {
    const out = new Uint8Array(length)
    let i = 0
    while (i < length) {
      let w = this.#nextU64()
      for (let b = 0; b < 8 && i < length; b++) {
        out[i++] = Number(w & 0xffn)
        w >>= 8n
      }
    }
    return out
  }

  async httpGet(url: string): Promise<IoHttpResponse> {
    const hit = this.#httpTable.get(url)
    if (!hit) return { status: 404, body: `not mocked: ${url}` }
    return { ...hit }
  }

  async readProfileSnapshot(): Promise<string> {
    if (!this.#profileJson) return ""
    return typeof this.#profileJson === "function" ? await this.#profileJson() : this.#profileJson
  }
}

function concatBytes(chunks: Uint8Array[]): Uint8Array {
  let len = 0
  for (const c of chunks) len += c.length
  const out = new Uint8Array(len)
  let off = 0
  for (const c of chunks) {
    out.set(c, off)
    off += c.length
  }
  return out
}
