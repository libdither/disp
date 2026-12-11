/// Cross-platform capability-secure IO host contract (`src/io/host.ts`).
///
/// Intentionally imports ZERO `node:*` modules so the exact same interface, path normalizer,
/// and capability guard work identically across Node.js (Linux/macOS/Windows), Bun, Deno,
/// browsers (Disp playground), WASI-compatible Wasm modules, and in-memory test sandboxes.

export type IoPlatform = "linux" | "darwin" | "win32" | "browser" | "memory" | "wasi"

export interface IoFileStat {
  size: number
  isFile: boolean
  isDir: boolean
  mtimeMs: number
}

export interface IoHttpResponse {
  status: number
  body: string
}

export interface IoExecResult {
  exitCode: number
  stdout: string
  stderr: string
}

export interface IoCapabilities {
  stdio?: {
    stdout?: boolean
    stderr?: boolean
    stdin?: boolean
  }
  fs?: {
    readRoots?: string[]
    writeRoots?: string[]
    allowAllRead?: boolean
    allowAllWrite?: boolean
  }
  clock?: {
    allowWallClock?: boolean
    allowMonotonic?: boolean
    allowSleep?: boolean
  }
  env?: {
    allowVars?: string[] | "*"
    allowArgs?: boolean
    allowCwd?: boolean
  }
  rand?: {
    allowRandom?: boolean
  }
  net?: {
    allowHosts?: string[] | "*"
  }
  proc?: {
    /** Exact command names (e.g. `["claude"]`) or `"*"` permitted for `Proc/exec`. Default: denied. */
    allowCommands?: string[] | "*"
  }
  exit?: {
    allowExit?: boolean
  }
}

/// Default safe capability set: stdio + clock + platform only (no filesystem, env, exec, or network).
export const DEFAULT_STDIO_CAPS: IoCapabilities = {
  stdio: { stdout: true, stderr: true, stdin: true },
  clock: { allowWallClock: true, allowMonotonic: true, allowSleep: false },
  exit: { allowExit: true },
}

/// Permissive capability set for trusted local execution (`--allow-all-io`).
export const ALL_IO_CAPS: IoCapabilities = {
  stdio: { stdout: true, stderr: true, stdin: true },
  fs: { allowAllRead: true, allowAllWrite: true },
  clock: { allowWallClock: true, allowMonotonic: true, allowSleep: true },
  env: { allowVars: "*", allowArgs: true, allowCwd: true },
  rand: { allowRandom: true },
  net: { allowHosts: "*" },
  proc: { allowCommands: "*" },
  exit: { allowExit: true },
}

/// Typed control-flow signal raised by `Proc/exit` or WASI `proc_exit` so embedded/browser/test
/// executors capture exit codes cleanly instead of terminating the host process.
export class IoExitSignal extends Error {
  readonly exitCode: number
  constructor(exitCode: number) {
    super(`io: process exited with code ${exitCode}`)
    this.name = "IoExitSignal"
    this.exitCode = exitCode
  }
}

/// Raised whenever a Disp or Wasm program attempts an IO operation outside its granted capabilities.
export class IoCapabilityError extends Error {
  readonly capability: string
  readonly target?: string
  constructor(capability: string, target?: string) {
    super(target ? `io: capability denied (${capability} for ${target})` : `io: capability denied (${capability})`)
    this.name = "IoCapabilityError"
    this.capability = capability
    this.target = target
  }
}

/// Normalize a path into canonical POSIX virtual form (converting Windows `\` separators and
/// collapsing `.` / `..` segments cleanly). Preserves leading `/` for absolute paths.
export function normalizeVirtualPath(raw: string): string {
  const replaced = raw.replace(/\\/g, "/")
  // Handle Windows drive letter prefix like `C:/foo` -> `/C:/foo` for uniform prefix checks
  const winDrive = /^([A-Za-z]:)(\/.*)?$/.exec(replaced)
  const isAbs = replaced.startsWith("/") || winDrive !== null
  const body = winDrive ? `${winDrive[1]!.toUpperCase()}${winDrive[2] ?? "/"}` : replaced
  const parts = body.split("/")
  const out: string[] = []
  for (const p of parts) {
    if (!p || p === ".") continue
    if (p === "..") {
      if (out.length > 0 && out[out.length - 1] !== "..") {
        // Never pop past a Windows drive root
        if (!(winDrive && out.length === 1)) out.pop()
      } else if (!isAbs) {
        out.push("..")
      }
    } else {
      out.push(p)
    }
  }
  return (isAbs ? "/" : "") + out.join("/")
}

/// Check whether `target` lies inside one of `roots` after canonical normalization.
export function isPathWithinRoots(target: string, roots: readonly string[]): boolean {
  const normTarget = normalizeVirtualPath(target)
  for (const r of roots) {
    const normRoot = normalizeVirtualPath(r).replace(/\/+$/, "") || "/"
    if (normRoot === "/") return normTarget.startsWith("/")
    if (normTarget === normRoot || normTarget.startsWith(normRoot + "/")) return true
  }
  return false
}

/// Unified cross-platform host interface backing BOTH Disp `Eff` programs and Wasm/WASI modules.
export interface IoHost {
  readonly platformName: IoPlatform

  // Stdio
  print(text: string): Promise<void>
  eprint(text: string): Promise<void>
  writeStdout(bytes: Uint8Array): Promise<number>
  writeStderr(bytes: Uint8Array): Promise<number>
  readLine(): Promise<string>
  readStdinAll(): Promise<string>

  // Filesystem
  readFile(path: string): Promise<string>
  writeFile(path: string, content: string): Promise<void>
  readBytes(path: string): Promise<Uint8Array>
  writeBytes(path: string, bytes: Uint8Array): Promise<void>
  exists(path: string): Promise<boolean>
  listDir(path: string): Promise<string[]>
  mkdir(path: string): Promise<void>
  remove(path: string): Promise<void>
  rename?(src: string, dst: string): Promise<void>
  stat(path: string): Promise<IoFileStat>

  // Clock
  nowMs(): Promise<number>
  monotonicNs(): Promise<bigint>
  sleepMs(ms: number): Promise<void>

  // Environment & Process
  getEnv(key: string): Promise<string | null>
  allEnv(): Promise<Record<string, string>>
  args(): Promise<string[]>
  cwd(): Promise<string>
  exit(code: number): never
  exec?(cmd: string, args: string[], stdin: string): Promise<IoExecResult>

  // Randomness
  randomU64(): Promise<bigint>
  randomBytes(length: number): Promise<Uint8Array>

  // Network (optional capability)
  httpGet(url: string): Promise<IoHttpResponse>

  // Optional deterministic timing record/replay hook for silicon benchmarks (`Runtime/bench_x86*`).
  recordTiming?(tag: string, measured: bigint): Promise<bigint>
  // Optional profile snapshot JSON loader for `Runtime/read_profile` (recorded/replayed deterministically).
  readProfileSnapshot?(): Promise<string>

  close?(): Promise<void> | void
}

/// Wraps any `IoHost` to enforce fine-grained `IoCapabilities` before delegating.
export class CapabilityGuardedHost implements IoHost {
  readonly #inner: IoHost
  readonly #caps: IoCapabilities
  readonly #cwd?: string
  readonly platformName: IoPlatform

  constructor(inner: IoHost, caps: IoCapabilities = DEFAULT_STDIO_CAPS, cwd?: string) {
    this.#inner = inner
    this.#caps = caps
    this.#cwd = cwd ? normalizeVirtualPath(cwd) : undefined
    this.platformName = inner.platformName
  }

  #resolvePath(p: string): string {
    const norm = normalizeVirtualPath(p)
    if (!this.#cwd || norm.startsWith("/")) return norm
    return normalizeVirtualPath(this.#cwd === "/" ? `/${norm}` : `${this.#cwd}/${norm}`)
  }

  #checkRead(p: string): void {
    const fs = this.#caps.fs
    if (fs?.allowAllRead) return
    if (fs?.readRoots && isPathWithinRoots(this.#resolvePath(p), fs.readRoots)) return
    throw new IoCapabilityError("fs.read", p)
  }

  #checkWrite(p: string): void {
    const fs = this.#caps.fs
    if (fs?.allowAllWrite) return
    if (fs?.writeRoots && isPathWithinRoots(this.#resolvePath(p), fs.writeRoots)) return
    throw new IoCapabilityError("fs.write", p)
  }

  async print(text: string): Promise<void> {
    if (!this.#caps.stdio?.stdout) throw new IoCapabilityError("stdio.stdout")
    return this.#inner.print(text)
  }
  async eprint(text: string): Promise<void> {
    if (!this.#caps.stdio?.stderr) throw new IoCapabilityError("stdio.stderr")
    return this.#inner.eprint(text)
  }
  async writeStdout(bytes: Uint8Array): Promise<number> {
    if (!this.#caps.stdio?.stdout) throw new IoCapabilityError("stdio.stdout")
    return this.#inner.writeStdout(bytes)
  }
  async writeStderr(bytes: Uint8Array): Promise<number> {
    if (!this.#caps.stdio?.stderr) throw new IoCapabilityError("stdio.stderr")
    return this.#inner.writeStderr(bytes)
  }
  async readLine(): Promise<string> {
    if (!this.#caps.stdio?.stdin) throw new IoCapabilityError("stdio.stdin")
    return this.#inner.readLine()
  }
  async readStdinAll(): Promise<string> {
    if (!this.#caps.stdio?.stdin) throw new IoCapabilityError("stdio.stdin")
    return this.#inner.readStdinAll()
  }

  async readFile(path: string): Promise<string> {
    this.#checkRead(path)
    return this.#inner.readFile(path)
  }
  async writeFile(path: string, content: string): Promise<void> {
    this.#checkWrite(path)
    return this.#inner.writeFile(path, content)
  }
  async readBytes(path: string): Promise<Uint8Array> {
    this.#checkRead(path)
    return this.#inner.readBytes(path)
  }
  async writeBytes(path: string, bytes: Uint8Array): Promise<void> {
    this.#checkWrite(path)
    return this.#inner.writeBytes(path, bytes)
  }
  async exists(path: string): Promise<boolean> {
    this.#checkRead(path)
    return this.#inner.exists(path)
  }
  async listDir(path: string): Promise<string[]> {
    this.#checkRead(path)
    return this.#inner.listDir(path)
  }
  async mkdir(path: string): Promise<void> {
    this.#checkWrite(path)
    return this.#inner.mkdir(path)
  }
  async remove(path: string): Promise<void> {
    this.#checkWrite(path)
    return this.#inner.remove(path)
  }
  async rename(src: string, dst: string): Promise<void> {
    this.#checkWrite(src)
    this.#checkWrite(dst)
    if (!this.#inner.rename) throw new Error("io: rename unsupported by host")
    return this.#inner.rename(src, dst)
  }
  async stat(path: string): Promise<IoFileStat> {
    this.#checkRead(path)
    return this.#inner.stat(path)
  }

  async nowMs(): Promise<number> {
    if (!this.#caps.clock?.allowWallClock) throw new IoCapabilityError("clock.wall")
    return this.#inner.nowMs()
  }
  async monotonicNs(): Promise<bigint> {
    if (!this.#caps.clock?.allowMonotonic) throw new IoCapabilityError("clock.monotonic")
    return this.#inner.monotonicNs()
  }
  async sleepMs(ms: number): Promise<void> {
    if (!this.#caps.clock?.allowSleep) throw new IoCapabilityError("clock.sleep")
    return this.#inner.sleepMs(ms)
  }

  async getEnv(key: string): Promise<string | null> {
    const allow = this.#caps.env?.allowVars
    if (allow === "*" || (Array.isArray(allow) && allow.includes(key))) {
      return this.#inner.getEnv(key)
    }
    throw new IoCapabilityError("env.get", key)
  }
  async allEnv(): Promise<Record<string, string>> {
    const allow = this.#caps.env?.allowVars
    if (!allow) return {}
    const full = await this.#inner.allEnv()
    if (allow === "*") return full
    const filtered: Record<string, string> = {}
    for (const k of allow) if (k in full) filtered[k] = full[k]!
    return filtered
  }
  async args(): Promise<string[]> {
    if (!this.#caps.env?.allowArgs) throw new IoCapabilityError("env.args")
    return this.#inner.args()
  }
  async cwd(): Promise<string> {
    if (!this.#caps.env?.allowCwd) throw new IoCapabilityError("env.cwd")
    return this.#inner.cwd()
  }
  exit(code: number): never {
    if (!this.#caps.exit?.allowExit) throw new IoCapabilityError("proc.exit")
    return this.#inner.exit(code)
  }
  async exec(cmd: string, args: string[], stdin: string): Promise<IoExecResult> {
    const allow = this.#caps.proc?.allowCommands
    if (!allow || (allow !== "*" && !allow.includes(cmd))) {
      throw new IoCapabilityError("proc.exec", cmd)
    }
    if (!this.#inner.exec) throw new Error("io: proc.exec unsupported by host")
    return this.#inner.exec(cmd, args, stdin)
  }

  async randomU64(): Promise<bigint> {
    if (!this.#caps.rand?.allowRandom) throw new IoCapabilityError("rand")
    return this.#inner.randomU64()
  }
  async randomBytes(length: number): Promise<Uint8Array> {
    if (!this.#caps.rand?.allowRandom) throw new IoCapabilityError("rand")
    return this.#inner.randomBytes(length)
  }

  async httpGet(url: string): Promise<IoHttpResponse> {
    const allow = this.#caps.net?.allowHosts
    if (!allow) throw new IoCapabilityError("net.http", url)
    if (allow !== "*") {
      const host = new URL(url).hostname
      if (!allow.includes(host)) throw new IoCapabilityError("net.http", host)
    }
    return this.#inner.httpGet(url)
  }

  async recordTiming(tag: string, measured: bigint): Promise<bigint> {
    return this.#inner.recordTiming ? this.#inner.recordTiming(tag, measured) : measured
  }
  async readProfileSnapshot(): Promise<string> {
    return this.#inner.readProfileSnapshot ? this.#inner.readProfileSnapshot() : ""
  }

  close(): Promise<void> | void {
    return this.#inner.close?.()
  }
}
