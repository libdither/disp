/// Deterministic record-and-replay wrappers over any `IoHost` (`src/io/replay.ts`).
///
/// Mirrors Disp's `Eff.handle_replay` (`lib/search/eff.disp`) at the host boundary:
///   - `RecordingIoHost` captures every performed IO operation into a JSON-serializable trace.
///   - `ReplayIoHost` replays a trace offline with zero real IO and aborts on any divergence.

import { IoExitSignal, type IoExecResult, type IoFileStat, type IoHost, type IoHttpResponse, type IoPlatform } from "./host.js"

export interface IoTraceEntry {
  seq: number
  op: string
  arg: unknown
  response: unknown
}

function bytesToHex(b: Uint8Array): string {
  let out = ""
  for (let i = 0; i < b.length; i++) out += b[i]!.toString(16).padStart(2, "0")
  return out
}

function hexToBytes(hex: string): Uint8Array {
  const out = new Uint8Array(hex.length >> 1)
  for (let i = 0; i < out.length; i++) out[i] = parseInt(hex.slice(i * 2, i * 2 + 2), 16)
  return out
}

export class RecordingIoHost implements IoHost {
  readonly #inner: IoHost
  readonly trace: IoTraceEntry[] = []
  readonly platformName: IoPlatform

  constructor(inner: IoHost) {
    this.#inner = inner
    this.platformName = inner.platformName
  }

  #rec<T>(op: string, arg: unknown, response: T, serialized: unknown = response): T {
    this.trace.push({ seq: this.trace.length, op, arg, response: serialized })
    return response
  }

  async print(text: string): Promise<void> {
    await this.#inner.print(text)
    this.#rec("IO/print", text, null)
  }
  async eprint(text: string): Promise<void> {
    await this.#inner.eprint(text)
    this.#rec("IO/eprint", text, null)
  }
  async writeStdout(bytes: Uint8Array): Promise<number> {
    const n = await this.#inner.writeStdout(bytes)
    return this.#rec("IO/writeStdout", bytesToHex(bytes), n)
  }
  async writeStderr(bytes: Uint8Array): Promise<number> {
    const n = await this.#inner.writeStderr(bytes)
    return this.#rec("IO/writeStderr", bytesToHex(bytes), n)
  }
  async readLine(): Promise<string> {
    const s = await this.#inner.readLine()
    return this.#rec("IO/read_line", null, s)
  }
  async readStdinAll(): Promise<string> {
    const s = await this.#inner.readStdinAll()
    return this.#rec("IO/read_all", null, s)
  }

  async readFile(path: string): Promise<string> {
    const s = await this.#inner.readFile(path)
    return this.#rec("FS/read_file", path, s)
  }
  async writeFile(path: string, content: string): Promise<void> {
    await this.#inner.writeFile(path, content)
    this.#rec("FS/write_file", { path, content }, null)
  }
  async readBytes(path: string): Promise<Uint8Array> {
    const b = await this.#inner.readBytes(path)
    return this.#rec("FS/read_bytes", path, b, bytesToHex(b))
  }
  async writeBytes(path: string, bytes: Uint8Array): Promise<void> {
    await this.#inner.writeBytes(path, bytes)
    this.#rec("FS/write_bytes", { path, bytes: bytesToHex(bytes) }, null)
  }
  async exists(path: string): Promise<boolean> {
    const r = await this.#inner.exists(path)
    return this.#rec("FS/exists", path, r)
  }
  async listDir(path: string): Promise<string[]> {
    const r = await this.#inner.listDir(path)
    return this.#rec("FS/list_dir", path, r)
  }
  async mkdir(path: string): Promise<void> {
    await this.#inner.mkdir(path)
    this.#rec("FS/mkdir", path, null)
  }
  async remove(path: string): Promise<void> {
    await this.#inner.remove(path)
    this.#rec("FS/remove", path, null)
  }
  async rename(src: string, dst: string): Promise<void> {
    if (!this.#inner.rename) throw new Error("io: rename unsupported by inner host")
    await this.#inner.rename(src, dst)
    this.#rec("FS/rename", { src, dst }, null)
  }
  async stat(path: string): Promise<IoFileStat> {
    const r = await this.#inner.stat(path)
    return this.#rec("FS/stat", path, r)
  }

  async nowMs(): Promise<number> {
    const r = await this.#inner.nowMs()
    return this.#rec("Clock/now_ms", null, r)
  }
  async monotonicNs(): Promise<bigint> {
    const r = await this.#inner.monotonicNs()
    return this.#rec("Clock/monotonic_ns", null, r, r.toString())
  }
  async sleepMs(ms: number): Promise<void> {
    await this.#inner.sleepMs(ms)
    this.#rec("Clock/sleep_ms", ms, null)
  }

  async getEnv(key: string): Promise<string | null> {
    const r = await this.#inner.getEnv(key)
    return this.#rec("Env/get", key, r)
  }
  async allEnv(): Promise<Record<string, string>> {
    const r = await this.#inner.allEnv()
    return this.#rec("Env/all", null, r)
  }
  async args(): Promise<string[]> {
    const r = await this.#inner.args()
    return this.#rec("Env/args", null, r)
  }
  async cwd(): Promise<string> {
    const r = await this.#inner.cwd()
    return this.#rec("Env/cwd", null, r)
  }
  exit(code: number): never {
    this.#rec("Proc/exit", code, code)
    return this.#inner.exit(code)
  }
  async exec(cmd: string, args: string[], stdin: string): Promise<IoExecResult> {
    if (!this.#inner.exec) throw new Error("io: exec unsupported by inner host")
    const r = await this.#inner.exec(cmd, args, stdin)
    return this.#rec("Proc/exec", { cmd, args, stdin }, r)
  }

  async randomU64(): Promise<bigint> {
    const r = await this.#inner.randomU64()
    return this.#rec("Rand/u64", null, r, r.toString())
  }
  async randomBytes(length: number): Promise<Uint8Array> {
    const b = await this.#inner.randomBytes(length)
    return this.#rec("Rand/bytes", length, b, bytesToHex(b))
  }

  async httpGet(url: string): Promise<IoHttpResponse> {
    const r = await this.#inner.httpGet(url)
    return this.#rec("Net/http_get", url, r)
  }

  async recordTiming(tag: string, measured: bigint): Promise<bigint> {
    const r = this.#inner.recordTiming ? await this.#inner.recordTiming(tag, measured) : measured
    return this.#rec("Runtime/timing", tag, r, r.toString())
  }
  async readProfileSnapshot(): Promise<string> {
    const r = this.#inner.readProfileSnapshot ? await this.#inner.readProfileSnapshot() : ""
    return this.#rec("Runtime/read_profile", null, r)
  }

  close(): Promise<void> | void {
    return this.#inner.close?.()
  }
}

export class ReplayIoHost implements IoHost {
  readonly platformName: IoPlatform
  readonly #trace: readonly IoTraceEntry[]
  #cursor = 0

  constructor(trace: readonly IoTraceEntry[], platformName: IoPlatform = "memory") {
    this.#trace = trace
    this.platformName = platformName
  }

  get consumed(): number {
    return this.#cursor
  }
  get remaining(): number {
    return this.#trace.length - this.#cursor
  }

  #next(op: string, arg: unknown): unknown {
    if (this.#cursor >= this.#trace.length) {
      throw new Error(`io-replay: trace exhausted at step ${this.#cursor} (program requested ${op})`)
    }
    const entry = this.#trace[this.#cursor++]!
    if (entry.op !== op || JSON.stringify(entry.arg) !== JSON.stringify(arg)) {
      throw new Error(
        `io-replay: divergence at step ${entry.seq}: expected ${entry.op}(${JSON.stringify(entry.arg)}), got ${op}(${JSON.stringify(arg)})`,
      )
    }
    return entry.response
  }

  async print(text: string): Promise<void> { this.#next("IO/print", text) }
  async eprint(text: string): Promise<void> { this.#next("IO/eprint", text) }
  async writeStdout(bytes: Uint8Array): Promise<number> { return this.#next("IO/writeStdout", bytesToHex(bytes)) as number }
  async writeStderr(bytes: Uint8Array): Promise<number> { return this.#next("IO/writeStderr", bytesToHex(bytes)) as number }
  async readLine(): Promise<string> { return this.#next("IO/read_line", null) as string }
  async readStdinAll(): Promise<string> { return this.#next("IO/read_all", null) as string }
  async readFile(path: string): Promise<string> { return this.#next("FS/read_file", path) as string }
  async writeFile(path: string, content: string): Promise<void> { this.#next("FS/write_file", { path, content }) }
  async readBytes(path: string): Promise<Uint8Array> { return hexToBytes(this.#next("FS/read_bytes", path) as string) }
  async writeBytes(path: string, bytes: Uint8Array): Promise<void> { this.#next("FS/write_bytes", { path, bytes: bytesToHex(bytes) }) }
  async exists(path: string): Promise<boolean> { return this.#next("FS/exists", path) as boolean }
  async listDir(path: string): Promise<string[]> { return this.#next("FS/list_dir", path) as string[] }
  async mkdir(path: string): Promise<void> { this.#next("FS/mkdir", path) }
  async remove(path: string): Promise<void> { this.#next("FS/remove", path) }
  async rename(src: string, dst: string): Promise<void> { this.#next("FS/rename", { src, dst }) }
  async stat(path: string): Promise<IoFileStat> { return this.#next("FS/stat", path) as IoFileStat }
  async nowMs(): Promise<number> { return this.#next("Clock/now_ms", null) as number }
  async monotonicNs(): Promise<bigint> { return BigInt(this.#next("Clock/monotonic_ns", null) as string) }
  async sleepMs(ms: number): Promise<void> { this.#next("Clock/sleep_ms", ms) }
  async getEnv(key: string): Promise<string | null> { return this.#next("Env/get", key) as string | null }
  async allEnv(): Promise<Record<string, string>> { return this.#next("Env/all", null) as Record<string, string> }
  async args(): Promise<string[]> { return this.#next("Env/args", null) as string[] }
  async cwd(): Promise<string> { return this.#next("Env/cwd", null) as string }
  exit(code: number): never {
    this.#next("Proc/exit", code)
    throw new IoExitSignal(code)
  }
  async exec(cmd: string, args: string[], stdin: string): Promise<IoExecResult> {
    return this.#next("Proc/exec", { cmd, args, stdin }) as IoExecResult
  }
  async randomU64(): Promise<bigint> { return BigInt(this.#next("Rand/u64", null) as string) }
  async randomBytes(length: number): Promise<Uint8Array> { return hexToBytes(this.#next("Rand/bytes", length) as string) }
  async httpGet(url: string): Promise<IoHttpResponse> { return this.#next("Net/http_get", url) as IoHttpResponse }
  async recordTiming(tag: string, _measured: bigint): Promise<bigint> { return BigInt(this.#next("Runtime/timing", tag) as string) }
  async readProfileSnapshot(): Promise<string> { return this.#next("Runtime/read_profile", null) as string }
}
