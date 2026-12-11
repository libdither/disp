/// Cross-platform Node.js `IoHost` (`src/io/node.ts`) supporting Linux, macOS, and Windows.
///
/// Always wrap with `CapabilityGuardedHost` (or construct via `createNodeIoHost(caps)`) to
/// enforce filesystem root sandboxing, env allowlists, and network host policies.

import { spawn } from "node:child_process"
import { randomBytes as nodeRandomBytes } from "node:crypto"
import { access, mkdir as fsMkdir, readdir, readFile as fsReadFile, rename as fsRename, rm, stat as fsStat, writeFile as fsWriteFile } from "node:fs/promises"
import { dirname, resolve as pathResolve } from "node:path"
import { createInterface, type Interface } from "node:readline"
import {
  CapabilityGuardedHost,
  DEFAULT_STDIO_CAPS,
  IoExitSignal,
  type IoCapabilities,
  type IoExecResult,
  type IoFileStat,
  type IoHost,
  type IoHttpResponse,
  type IoPlatform,
} from "./host.js"

function detectNodePlatform(): IoPlatform {
  if (process.platform === "darwin") return "darwin"
  if (process.platform === "win32") return "win32"
  return "linux"
}

export interface NodeIoHostOptions {
  cwd?: string
  args?: string[]
  stdout?: NodeJS.WritableStream
  stderr?: NodeJS.WritableStream
  stdin?: NodeJS.ReadableStream
  execTimeoutMs?: number
  profilePath?: string
}

export class NodeIoHost implements IoHost {
  readonly platformName: IoPlatform = detectNodePlatform()
  #cwd: string
  #args: string[]
  #stdout: NodeJS.WritableStream
  #stderr: NodeJS.WritableStream
  #stdin: NodeJS.ReadableStream
  #execTimeoutMs: number
  #profilePath?: string
  #rl: Interface | null = null

  constructor(opts: NodeIoHostOptions = {}) {
    this.#cwd = pathResolve(opts.cwd ?? process.cwd())
    this.#args = opts.args ?? process.argv.slice(1)
    this.#stdout = opts.stdout ?? process.stdout
    this.#stderr = opts.stderr ?? process.stderr
    this.#stdin = opts.stdin ?? process.stdin
    this.#execTimeoutMs = opts.execTimeoutMs ?? 120_000
    this.#profilePath = opts.profilePath ? pathResolve(this.#cwd, opts.profilePath) : undefined
  }

  #abs(p: string): string {
    return pathResolve(this.#cwd, p)
  }

  async print(text: string): Promise<void> {
    this.#stdout.write(text + "\n")
  }
  async eprint(text: string): Promise<void> {
    this.#stderr.write(text + "\n")
  }
  async writeStdout(bytes: Uint8Array): Promise<number> {
    this.#stdout.write(bytes)
    return bytes.length
  }
  async writeStderr(bytes: Uint8Array): Promise<number> {
    this.#stderr.write(bytes)
    return bytes.length
  }
  async readLine(): Promise<string> {
    if (!this.#rl) this.#rl = createInterface({ input: this.#stdin, crlfDelay: Infinity })
    return await new Promise<string>(resolve => {
      const iface = this.#rl!
      const onLine = (line: string) => { cleanup(); resolve(line) }
      const onClose = () => { cleanup(); resolve("") }
      const cleanup = () => { iface.off("line", onLine); iface.off("close", onClose) }
      iface.once("line", onLine)
      iface.once("close", onClose)
    })
  }
  async readStdinAll(): Promise<string> {
    const chunks: Buffer[] = []
    for await (const chunk of this.#stdin) {
      chunks.push(typeof chunk === "string" ? Buffer.from(chunk) : Buffer.from(chunk as Uint8Array))
    }
    return Buffer.concat(chunks).toString("utf8")
  }

  async readFile(path: string): Promise<string> {
    return fsReadFile(this.#abs(path), "utf8")
  }
  async writeFile(path: string, content: string): Promise<void> {
    const p = this.#abs(path)
    await fsMkdir(dirname(p), { recursive: true })
    await fsWriteFile(p, content, "utf8")
  }
  async readBytes(path: string): Promise<Uint8Array> {
    const buf = await fsReadFile(this.#abs(path))
    return new Uint8Array(buf.buffer, buf.byteOffset, buf.byteLength)
  }
  async writeBytes(path: string, bytes: Uint8Array): Promise<void> {
    const p = this.#abs(path)
    await fsMkdir(dirname(p), { recursive: true })
    await fsWriteFile(p, bytes)
  }
  async exists(path: string): Promise<boolean> {
    try {
      await access(this.#abs(path))
      return true
    } catch {
      return false
    }
  }
  async listDir(path: string): Promise<string[]> {
    const entries = await readdir(this.#abs(path))
    return entries.sort()
  }
  async mkdir(path: string): Promise<void> {
    await fsMkdir(this.#abs(path), { recursive: true })
  }
  async remove(path: string): Promise<void> {
    await rm(this.#abs(path), { recursive: true, force: true })
  }
  async rename(src: string, dst: string): Promise<void> {
    const absDst = this.#abs(dst)
    await fsMkdir(dirname(absDst), { recursive: true })
    await fsRename(this.#abs(src), absDst)
  }
  async stat(path: string): Promise<IoFileStat> {
    const st = await fsStat(this.#abs(path))
    return { size: st.size, isFile: st.isFile(), isDir: st.isDirectory(), mtimeMs: st.mtimeMs }
  }

  async nowMs(): Promise<number> {
    return Date.now()
  }
  async monotonicNs(): Promise<bigint> {
    return process.hrtime.bigint()
  }
  async sleepMs(ms: number): Promise<void> {
    await new Promise<void>(r => setTimeout(r, Math.max(0, ms)))
  }

  async getEnv(key: string): Promise<string | null> {
    const v = process.env[key]
    return v === undefined ? null : v
  }
  async allEnv(): Promise<Record<string, string>> {
    const out: Record<string, string> = {}
    for (const [k, v] of Object.entries(process.env)) if (v !== undefined) out[k] = v
    return out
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
    return await new Promise<IoExecResult>((resolve, reject) => {
      const useGroup = process.platform !== "win32"
      const child = spawn(cmd, args, {
        cwd: this.#cwd,
        stdio: ["pipe", "pipe", "pipe"],
        detached: useGroup,
      })
      const outChunks: Buffer[] = []
      const errChunks: Buffer[] = []
      let settled = false
      const killTree = (): void => {
        if (useGroup && child.pid) {
          try {
            process.kill(-child.pid, "SIGKILL")
            return
          } catch {
            // Fall back to direct child kill if the process group already exited
          }
        }
        try {
          child.kill("SIGKILL")
        } catch {
          // Ignore already-exited child
        }
      }
      const finish = (fn: () => void): void => {
        if (settled) return
        settled = true
        clearTimeout(timer)
        fn()
      }
      const timer = setTimeout(() => {
        killTree()
        child.stdin?.destroy()
        child.stdout?.destroy()
        child.stderr?.destroy()
        child.unref()
        finish(() => reject(new Error(`proc.exec timed out after ${this.#execTimeoutMs}ms (${cmd})`)))
      }, this.#execTimeoutMs)
      child.stdout.on("data", (d: Buffer) => outChunks.push(d))
      child.stderr.on("data", (d: Buffer) => errChunks.push(d))
      child.on("error", err => {
        finish(() => reject(err))
      })
      child.on("close", code => {
        const stdout = Buffer.concat(outChunks).toString("utf8")
        const stderr = Buffer.concat(errChunks).toString("utf8")
        finish(() => resolve({ exitCode: code ?? 1, stdout, stderr }))
      })
      if (stdin.length > 0) child.stdin.write(stdin)
      child.stdin.end()
    })
  }

  async randomU64(): Promise<bigint> {
    const b = nodeRandomBytes(8)
    return b.readBigUInt64LE(0)
  }
  async randomBytes(length: number): Promise<Uint8Array> {
    const b = nodeRandomBytes(length)
    return new Uint8Array(b.buffer, b.byteOffset, b.byteLength)
  }

  async httpGet(url: string): Promise<IoHttpResponse> {
    const res = await fetch(url)
    return { status: res.status, body: await res.text() }
  }

  async readProfileSnapshot(): Promise<string> {
    if (!this.#profilePath) return ""
    try {
      return await fsReadFile(this.#profilePath, "utf8")
    } catch {
      return ""
    }
  }

  close(): void {
    if (this.#rl) {
      this.#rl.close()
      this.#rl = null
    }
  }
}

/// Create a capability-guarded cross-platform Node `IoHost` (canonicalizing any relative root paths).
export function createNodeIoHost(caps: IoCapabilities = DEFAULT_STDIO_CAPS, opts: NodeIoHostOptions = {}): IoHost {
  const cwd = pathResolve(opts.cwd ?? process.cwd())
  const normalizedCaps: IoCapabilities = {
    ...caps,
    fs: caps.fs
      ? {
          ...caps.fs,
          readRoots: caps.fs.readRoots?.map(r => pathResolve(cwd, r)),
          writeRoots: caps.fs.writeRoots?.map(r => pathResolve(cwd, r)),
        }
      : undefined,
  }
  return new CapabilityGuardedHost(new NodeIoHost({ ...opts, cwd }), normalizedCaps, cwd)
}
